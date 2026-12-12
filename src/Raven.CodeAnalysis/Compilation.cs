using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Scripting;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation : BinaryOperatorServices, FunctionExpressionServices, BoundNodeTypeProvider, MatchExhaustivenessServices, CallbackInferenceServices
{
    private readonly object _setupLock = new();
    private NamespaceSymbol? _globalNamespace;
    private readonly SyntaxTree[] _syntaxTrees;
    private readonly SyntaxTree[] _macroSyntaxTrees;
    private readonly MetadataReference[] _references;
    private readonly MacroReference[] _macroReferences;
    internal SyntaxTree? SyntaxTreeWithFileScopedCode;
    private readonly ConcurrentDictionary<MetadataReference, AssemblySymbol> _metadataReferenceSymbols = new();
    private readonly ConcurrentDictionary<SyntaxTree, SourceDiagnosticSuppressionMap> _sourceDiagnosticSuppressionMaps = new();
    private readonly ConcurrentDictionary<SyntaxTree, ImmutableArray<GlobalStatementSyntax>> _bindableGlobalStatementsCache = new();
    private readonly ConcurrentDictionary<SyntaxTree, bool> _hasNonGlobalMembersCache = new();
    private readonly ConcurrentDictionary<string, object> _namespaceSymbolCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, object> _metadataTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, object> _metadataReferenceTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, object> _preferredMetadataTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, object> _scopedMetadataTypeCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<SpecialType, NamedTypeSymbol> _specialTypeCache = new();
    private readonly DescriptorState _descriptorState = new();
    private static readonly object s_missingMetadataType = new();
    private readonly CompilationTarget _target;
    private ISemanticDataLoader _semanticDataLoader;
    private GlobalBinder _globalBinder;
    private bool setup;
    private ErrorTypeSymbolImplementation _errorTypeSymbol;
    private NullTypeSymbol _nullTypeSymbol;
    private UnitTypeSymbol _unitTypeSymbol;
    private readonly object _semanticModelSetupGate = new();
    private bool _sourceTypesInitialized;
    private bool _isPopulatingSourceTypes;
    private int _sourceNamespaceLookupDeclarationCompletionSuppression;
    private int _semanticModelSetupThreadId;
    private readonly object _declarationGate = new();
    private readonly object _declarationTableGate = new();
    private bool _sourceTypeDeclarationsDeclared;
    private bool _sourceDeclarationsDeclared;
    private volatile bool _sourceDeclarationsComplete;
    private bool _isDeclaringSourceTypes;
    private int _sourceDeclarationThreadId;
    private readonly Dictionary<SyntaxTree, TopLevelProgramMembers> _topLevelProgramMembers = new();
    private readonly Dictionary<string, SynthesizedNamespaceMembersClassSymbol> _namespaceMembersContainers = new(StringComparer.Ordinal);
    private BoundNodeFactory? _boundNodeFactory;
    private DeclarationTable? _declarationTable;
    private DeclarationTable? _previousDeclarationTableForReuse;
    private ErrorSymbolImplementation _errorSymbol;
    private bool isSettingUp;
    private int _setupThreadId;
    private MacroRegistry? _macroRegistry;
    private ImmutableArray<MacroReference> _activeMacroReferences;
    private ImmutableArray<Diagnostic> _macroPartitionDiagnostics = ImmutableArray<Diagnostic>.Empty;
    private CompilationSymbolLookup? _symbolLookup;
    private SourceDeclarationIndex? _sourceDeclarationIndex;
    private ImmutableArray<Diagnostic> _generatorDiagnostics = ImmutableArray<Diagnostic>.Empty;
    private SubmissionCompilationState? _submissionState;
    private int _runtimeSupportsAsyncMethods = -1;

    internal bool IsSourceNamespaceLookupDeclarationCompletionSuppressed =>
        Volatile.Read(ref _sourceNamespaceLookupDeclarationCompletionSuppression) > 0;

    internal IDisposable SuppressSourceNamespaceLookupDeclarationCompletion()
    {
        Interlocked.Increment(ref _sourceNamespaceLookupDeclarationCompletionSuppression);
        return new SourceNamespaceLookupDeclarationCompletionSuppression(this);
    }

    private sealed class SourceNamespaceLookupDeclarationCompletionSuppression : IDisposable
    {
        private Compilation? _compilation;

        public SourceNamespaceLookupDeclarationCompletionSuppression(Compilation compilation)
        {
            _compilation = compilation;
        }

        public void Dispose()
        {
            var compilation = Interlocked.Exchange(ref _compilation, null);
            if (compilation is not null)
                Interlocked.Decrement(ref compilation._sourceNamespaceLookupDeclarationCompletionSuppression);
        }
    }

    private Compilation(
        string? assemblyName,
        SyntaxTree[] syntaxTrees,
        SyntaxTree[] macroSyntaxTrees,
        MetadataReference[] references,
        MacroReference[] macroReferences,
        CompilationOptions? options = null,
        ImmutableArray<Diagnostic> generatorDiagnostics = default,
        ScriptCompilationInfo? scriptCompilationInfo = null)
    {
        if (scriptCompilationInfo is not null)
            ValidateScriptCompilation(syntaxTrees, scriptCompilationInfo);

        AssemblyName = string.IsNullOrWhiteSpace(assemblyName) ? "assembly" : assemblyName;
        _syntaxTrees = syntaxTrees;
        _macroSyntaxTrees = macroSyntaxTrees;
        _references = references;
        _macroReferences = macroReferences;
        Options = options ?? new CompilationOptions();
        _target = new CompilationTarget(this);
        ScriptCompilationInfo = scriptCompilationInfo;
        _generatorDiagnostics = generatorDiagnostics.IsDefault
            ? ImmutableArray<Diagnostic>.Empty
            : generatorDiagnostics;
    }

    internal GlobalBinder GlobalBinder => _globalBinder ??= new GlobalBinder(this);

    internal CompilationSymbolLookup SymbolLookup => _symbolLookup ??= new CompilationSymbolLookup(this);

    internal SourceDeclarationIndex SourceDeclarationIndex => _sourceDeclarationIndex ??= new SourceDeclarationIndex(this, _syntaxTrees);

    public string AssemblyName { get; }

    public CompilationOptions Options { get; }

    /// <summary>
    /// Gets whether runtime-async lowering is both requested and supported by
    /// the target framework reference assemblies.
    /// </summary>
    internal bool IsRuntimeAsyncEnabled
    {
        get
        {
            if (!Options.UseRuntimeAsync)
                return false;

            var cached = Volatile.Read(ref _runtimeSupportsAsyncMethods);
            if (cached >= 0)
                return cached == 1;

            var objectType = GetSpecialType(SpecialType.System_Object);
            var asyncHelpers = GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncHelpers");
            var supported = objectType.TypeKind is not TypeKind.Error &&
                            asyncHelpers is { TypeKind: TypeKind.Class, IsStatic: true } &&
                            SymbolEqualityComparer.Default.Equals(
                                objectType.ContainingAssembly,
                                asyncHelpers.ContainingAssembly) &&
                            HasRuntimeAsyncEntryPointContract(asyncHelpers);

            Interlocked.CompareExchange(ref _runtimeSupportsAsyncMethods, supported ? 1 : 0, -1);
            return Volatile.Read(ref _runtimeSupportsAsyncMethods) == 1;
        }
    }

    private static bool HasRuntimeAsyncEntryPointContract(NamedTypeSymbol asyncHelpers)
    {
        return asyncHelpers.GetMembers("HandleAsyncEntryPoint")
            .OfType<MethodSymbol>()
            .Any(static method =>
                method.IsStatic &&
                method.Arity == 0 &&
                method.Parameters.Length == 1);
    }

    /// <summary>
    /// Gets information about this compilation's script submission chain, or <see langword="null"/>
    /// when this is a regular compilation.
    /// </summary>
    public ScriptCompilationInfo? ScriptCompilationInfo { get; }

    /// <summary>
    /// Gets whether this compilation represents a script submission.
    /// </summary>
    public bool IsSubmission => ScriptCompilationInfo is not null;

    internal SubmissionCompilationState SubmissionState
        => LazyInitializer.EnsureInitialized(
            ref _submissionState,
            () => new SubmissionCompilationState(this));

    public PerformanceInstrumentation PerformanceInstrumentation => Options.PerformanceInstrumentation;

    public ILoweringTraceSink? LoweringTrace => Options.LoweringTrace;

    public IOverloadResolutionLogger? OverloadResolutionLogger => Options.OverloadResolutionLogger;

    public AssemblySymbol Assembly { get; private set; }

    public ModuleSymbol Module { get; private set; }

    public IEnumerable<MetadataReference> References => _references;
    public IEnumerable<MacroReference> MacroReferences
    {
        get
        {
            EnsureSetup();
            return _activeMacroReferences;
        }
    }

    public IEnumerable<AssemblySymbol> ReferencedAssemblySymbols => Module.ReferencedAssemblySymbols;

    public SyntaxTree[] SyntaxTrees => _syntaxTrees;

    /// <summary>
    /// Gets the syntax trees in the compile-time-only local macro partition.
    /// </summary>
    public SyntaxTree[] MacroSyntaxTrees => _macroSyntaxTrees;

    public ImmutableArray<Diagnostic> GeneratorDiagnostics => _generatorDiagnostics;

    public NamespaceSymbol GlobalNamespace
    {
        get
        {
            if (!isSettingUp)
            {
                EnsureSetup();
            }

            return _globalNamespace ??=
                new MergedNamespaceSymbol(
                    new NamespaceSymbol?[] { SourceGlobalNamespace }
                        .Concat(_metadataReferenceSymbols.Select(x => x.Value.GlobalNamespace))
                        .Where(static ns => ns is not null)
                        .Cast<NamespaceSymbol>(),
                    null);
        }
    }

    internal SourceNamespaceSymbol SourceGlobalNamespace { get; private set; }

    public NamespaceSymbol GetSourceGlobalNamespace()
    {
        EnsureSetup();
        return SourceGlobalNamespace.AsSourceNamespace();
    }

    /// <summary>Gets the reflection metadata core for the CLI target path.</summary>
    /// <exception cref="InvalidOperationException">Native-only metadata mode has no reflection core. Use GetAssemblyOrModuleSymbol on the supplied native reference.</exception>
    public Assembly CoreAssembly => _target.CoreAssembly;
    public Assembly RuntimeCoreAssembly => _target.RuntimeCoreAssembly;
    internal Assembly EmitCoreAssembly => _target.EmitCoreAssembly;

    internal BinderFactory BinderFactory { get; private set; }

    internal DeclarationTable DeclarationTable => Volatile.Read(ref _declarationTable) ?? EnsureDeclarationTableCreated();

    internal bool AreSourceDeclarationsDeclared => _sourceDeclarationsDeclared;

    internal SymbolFactory SymbolFactory { get; } = new SymbolFactory();

    internal bool TryGetVisibleValueScopeDeclarations(
        SyntaxNode scopeNode,
        out ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
    {
        declarations = default;
        if (scopeNode.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new VisibleValueScopeKey(scopeNode.Span, scopeNode.Kind);

        if (_descriptorState.VisibleValueScopeDeclarations.TryGetValue(syntaxTree, out var scopes) &&
            scopes.TryGetValue(key, out declarations))
        {
            return true;
        }

        if (TryGetTransferredVisibleValueScopeDeclarations(scopeNode, out declarations))
            return true;

        return false;
    }

    internal void StoreVisibleValueScopeDeclarations(
        SyntaxNode scopeNode,
        ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
    {
        if (scopeNode.SyntaxTree is not { } syntaxTree)
            return;

        var scopes = _descriptorState.VisibleValueScopeDeclarations.GetOrAdd(syntaxTree, _ => new());
        scopes[new VisibleValueScopeKey(scopeNode.Span, scopeNode.Kind)] = declarations;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(scopeNode, out var ownerDescriptor))
        {
            var ownerScopes = _descriptorState.VisibleValueScopeDeclarationsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerScopes[CreateOwnerRelativeDescriptorKey(ownerDescriptor, scopeNode)] = declarations;
        }
    }

    internal bool TryGetNodeInterestSymbolDescriptor(
        SyntaxNode node,
        out NodeInterestSymbolDescriptor descriptor)
    {
        descriptor = default;
        if (node.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new NodeInterestSymbolKey(node.Span, node.Kind);

        if (_descriptorState.NodeInterestSymbolDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredNodeInterestSymbolDescriptor(node, out descriptor))
            return true;

        return false;
    }

    internal void StoreNodeInterestSymbolDescriptor(
        SyntaxNode node,
        NodeInterestSymbolDescriptor descriptor)
    {
        if (node.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.NodeInterestSymbolDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new NodeInterestSymbolKey(node.Span, node.Kind)] = descriptor;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var ownerDescriptor))
        {
            var ownerDescriptors = _descriptorState.NodeInterestSymbolDescriptorsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerDescriptors[CreateOwnerRelativeDescriptorKey(ownerDescriptor, node)] = descriptor;
        }
    }

    internal bool TryGetContextualBindingRootDescriptor(
        SyntaxNode node,
        out ContextualBindingRootDescriptor descriptor)
    {
        descriptor = default;
        if (node.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new ContextualBindingRootKey(node.Span, node.Kind);

        if (_descriptorState.ContextualBindingRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredContextualBindingRootDescriptor(node, out descriptor))
            return true;

        return false;
    }

    internal void StoreContextualBindingRootDescriptor(
        SyntaxNode node,
        ContextualBindingRootDescriptor descriptor)
    {
        if (node.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.ContextualBindingRootDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new ContextualBindingRootKey(node.Span, node.Kind)] = descriptor;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var ownerDescriptor))
        {
            var ownerDescriptors = _descriptorState.ContextualBindingRootDescriptorsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerDescriptors[CreateOwnerRelativeDescriptorKey(ownerDescriptor, node)] = descriptor;
        }
    }

    internal bool TryGetInterestBindingRootDescriptor(
        SyntaxNode node,
        out InterestBindingRootDescriptor descriptor)
    {
        descriptor = default;
        if (node.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new InterestBindingRootKey(node.Span, node.Kind);

        if (_descriptorState.InterestBindingRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredInterestBindingRootDescriptor(node, out descriptor))
            return true;

        return false;
    }

    internal void StoreInterestBindingRootDescriptor(
        SyntaxNode node,
        InterestBindingRootDescriptor descriptor)
    {
        if (node.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.InterestBindingRootDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new InterestBindingRootKey(node.Span, node.Kind)] = descriptor;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var ownerDescriptor))
        {
            var ownerDescriptors = _descriptorState.InterestBindingRootDescriptorsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerDescriptors[CreateOwnerRelativeDescriptorKey(ownerDescriptor, node)] = descriptor;
        }
    }

    internal bool TryGetExecutableOwnerDescriptor(
        SyntaxNode node,
        out ExecutableOwnerDescriptor descriptor)
    {
        descriptor = default;
        if (node.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new ExecutableOwnerKey(node.Span, node.Kind);

        if (_descriptorState.ExecutableOwnerDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredExecutableOwnerDescriptor(node, out descriptor))
            return true;

        return false;
    }

    internal void StoreExecutableOwnerDescriptor(
        SyntaxNode node,
        ExecutableOwnerDescriptor descriptor)
    {
        if (node.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.ExecutableOwnerDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new ExecutableOwnerKey(node.Span, node.Kind)] = descriptor;
    }

    internal bool TryGetFunctionExpressionRebindRootDescriptor(
        FunctionExpressionSyntax functionExpression,
        out FunctionExpressionRebindRootDescriptor descriptor)
    {
        descriptor = default;
        if (functionExpression.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new FunctionExpressionRebindRootKey(functionExpression.Span, functionExpression.Kind);

        if (_descriptorState.FunctionExpressionRebindRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredFunctionExpressionRebindRootDescriptor(functionExpression, out descriptor))
            return true;

        return false;
    }

    internal void StoreFunctionExpressionRebindRootDescriptor(
        FunctionExpressionSyntax functionExpression,
        FunctionExpressionRebindRootDescriptor descriptor)
    {
        if (functionExpression.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.FunctionExpressionRebindRootDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new FunctionExpressionRebindRootKey(functionExpression.Span, functionExpression.Kind)] = descriptor;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(functionExpression, out var ownerDescriptor))
        {
            var ownerDescriptors = _descriptorState.FunctionExpressionRebindRootDescriptorsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerDescriptors[CreateOwnerRelativeDescriptorKey(ownerDescriptor, functionExpression)] = descriptor;
        }
    }

    internal bool TryGetBinderParentAnchorDescriptor(
        SyntaxNode node,
        out BinderParentAnchorDescriptor descriptor)
    {
        descriptor = default;
        if (node.SyntaxTree is not { } syntaxTree)
            return false;

        var key = new BinderParentAnchorKey(node.Span, node.Kind);

        if (_descriptorState.BinderParentAnchorDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
            descriptors.TryGetValue(key, out descriptor))
        {
            return true;
        }

        if (TryGetTransferredBinderParentAnchorDescriptor(node, out descriptor))
            return true;

        return false;
    }

    internal void StoreBinderParentAnchorDescriptor(
        SyntaxNode node,
        BinderParentAnchorDescriptor descriptor)
    {
        if (node.SyntaxTree is not { } syntaxTree)
            return;

        var descriptors = _descriptorState.BinderParentAnchorDescriptors.GetOrAdd(syntaxTree, _ => new());
        descriptors[new BinderParentAnchorKey(node.Span, node.Kind)] = descriptor;

        if (TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var ownerDescriptor))
        {
            var ownerDescriptors = _descriptorState.BinderParentAnchorDescriptorsByOwner.GetOrAdd(syntaxTree, _ => new());
            ownerDescriptors[CreateOwnerRelativeDescriptorKey(ownerDescriptor, node)] = descriptor;
        }
    }

    internal void RegisterChangedExecutableOwnerDescriptors(
        SyntaxTree syntaxTree,
        ImmutableArray<ExecutableOwnerDescriptor> descriptors)
    {
        _descriptorState.ChangedExecutableOwnerDescriptors[syntaxTree] = descriptors.IsDefaultOrEmpty
            ? ImmutableHashSet<ExecutableOwnerDescriptor>.Empty
            : descriptors.ToImmutableHashSet();
    }

    internal void RegisterExecutableOwnerChanges(
        SyntaxTree syntaxTree,
        ImmutableDictionary<ExecutableOwnerDescriptor, OwnerRelativeTextChange> ownerChanges)
    {
        if (ownerChanges.IsEmpty)
            return;

        var map = _descriptorState.ExecutableOwnerChanges.GetOrAdd(syntaxTree, _ => new());
        foreach (var (owner, change) in ownerChanges)
            map[owner] = change;
    }

    internal void RegisterMatchedExecutableOwners(
        SyntaxTree syntaxTree,
        ImmutableArray<MatchedExecutableOwner> matches)
    {
        if (matches.IsDefaultOrEmpty)
            return;

        var map = _descriptorState.MatchedExecutableOwners.GetOrAdd(syntaxTree, _ => new());
        foreach (var match in matches)
            map[match.CurrentOwner] = match;
    }

    internal void RegisterSemanticDiagnosticTransferBlocked(SyntaxTree syntaxTree)
        => _descriptorState.SemanticDiagnosticTransferBlockedSyntaxTrees[syntaxTree] = 0;

    internal bool IsSemanticDiagnosticTransferBlocked(SyntaxTree syntaxTree)
        => _descriptorState.SemanticDiagnosticTransferBlockedSyntaxTrees.ContainsKey(syntaxTree);

    internal bool IsChangedExecutableOwner(SyntaxNode node)
    {
        return _descriptorState.ChangedExecutableOwnerDescriptors.TryGetValue(node.SyntaxTree, out var descriptors) &&
               descriptors.Contains(new ExecutableOwnerDescriptor(node.Span, node.Kind));
    }

    internal bool TryGetExecutableOwnerChange(
        SyntaxNode node,
        out OwnerRelativeTextChange change)
    {
        change = default;
        return _descriptorState.ExecutableOwnerChanges.TryGetValue(node.SyntaxTree, out var changes) &&
               changes.TryGetValue(new ExecutableOwnerDescriptor(node.Span, node.Kind), out change);
    }

    internal ImmutableArray<ExecutableOwnerDescriptor> GetChangedExecutableOwnerDescriptorsForTesting(SyntaxTree syntaxTree)
    {
        return _descriptorState.ChangedExecutableOwnerDescriptors.TryGetValue(syntaxTree, out var descriptors)
            ? descriptors.ToImmutableArray()
            : ImmutableArray<ExecutableOwnerDescriptor>.Empty;
    }

    internal MatchedExecutableOwner? GetMatchedExecutableOwnerForTesting(SyntaxNode node)
    {
        return TryGetMatchedExecutableOwner(node, out var match)
            ? match
            : null;
    }

    internal bool TryGetMatchedExecutableOwner(
        SyntaxNode node,
        out MatchedExecutableOwner match)
    {
        match = default;

        if (!TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var ownerDescriptor))
            return false;

        return _descriptorState.MatchedExecutableOwners.TryGetValue(node.SyntaxTree, out var matches) &&
               matches.TryGetValue(ownerDescriptor, out match);
    }

    internal bool TryGetSemanticDiagnosticDescriptors(
        SyntaxNode owner,
        out ImmutableArray<SemanticDiagnosticDescriptor> descriptors)
    {
        descriptors = default;

        if (!TryGetSyntaxOnlyExecutableOwnerDescriptor(owner, out var ownerDescriptor))
            return false;

        if (_descriptorState.SemanticDiagnosticsByOwner.TryGetValue(owner.SyntaxTree, out var byOwner) &&
            byOwner.TryGetValue(ownerDescriptor, out descriptors))
        {
            return true;
        }

        if (_incrementalState is null)
            return false;

        if (_incrementalState.TryGetSemanticDiagnostics(owner.SyntaxTree, ownerDescriptor, out descriptors))
            return true;

        return TryGetTransferredOwnerRelativeDescriptor(
            owner,
            _incrementalState.TryGetSemanticDiagnostics,
            out descriptors);
    }

    internal void StoreSemanticDiagnosticDescriptors(
        SyntaxNode owner,
        ImmutableArray<SemanticDiagnosticDescriptor> descriptors)
    {
        if (!TryGetSyntaxOnlyExecutableOwnerDescriptor(owner, out var ownerDescriptor))
            return;

        var byOwner = _descriptorState.SemanticDiagnosticsByOwner.GetOrAdd(owner.SyntaxTree, _ => new());
        byOwner[ownerDescriptor] = descriptors;

        var byRelativeOwner = _descriptorState.SemanticDiagnosticsByRelativeOwner.GetOrAdd(owner.SyntaxTree, _ => new());
        byRelativeOwner[new OwnerRelativeDescriptorKey(ownerDescriptor, 0, owner.Span.Length, owner.Kind)] = descriptors;
    }

    internal bool HasTransferredSemanticDiagnosticsForTesting(SyntaxNode owner)
        => TryGetSemanticDiagnosticDescriptors(owner, out _);

    internal BoundNodeFactory BoundNodeFactory => _boundNodeFactory ??= new BoundNodeFactory(this);

    public Symbol ErrorSymbol => _errorSymbol ??= CreateErrorSymbol();

    public TypeSymbol ErrorTypeSymbol => _errorTypeSymbol ??= CreateErrorTypeSymbol();

    private ErrorSymbolImplementation CreateErrorSymbol()
    {
        EnsureSetup();
        return new ErrorSymbolImplementation("Error", GlobalNamespace, [], []);
    }

    private ErrorTypeSymbolImplementation CreateErrorTypeSymbol()
    {
        EnsureSetup();
        return new ErrorTypeSymbolImplementation("Error", GlobalNamespace, [], []);
    }

    public TypeSymbol NullTypeSymbol => _nullTypeSymbol ??= new NullTypeSymbol(this);
    public NamedTypeSymbol UnitTypeSymbol => _unitTypeSymbol ??= CreateUnitTypeSymbol();

    public static Compilation Create(string? assemblyName, SyntaxTree[] syntaxTrees, CompilationOptions? options = null)
    {
        return new Compilation(assemblyName, syntaxTrees, [], [], [], options);
    }

    public static Compilation Create(string? assemblyName, CompilationOptions? options = null)
    {
        return new Compilation(assemblyName, [], [], [], [], options);
    }

    public static Compilation Create(string? assemblyName, SyntaxTree[] syntaxTrees, MetadataReference[] references, CompilationOptions? options = null)
        => Create(assemblyName, syntaxTrees, references, [], options);

    public static Compilation Create(
        string? assemblyName,
        SyntaxTree[] syntaxTrees,
        MetadataReference[] references,
        MacroReference[] macroReferences,
        CompilationOptions? options = null)
        => new(assemblyName, syntaxTrees, [], ResolveReferences(references, options), macroReferences, options);

    private static MetadataReference[] ResolveReferences(MetadataReference[] references, CompilationOptions? options)
    {
        if (references.Length == 0 && options?.MetadataImportOptions is null)
            return [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)];

        return references;
    }

    /// <summary>
    /// Creates a compilation for one script or interactive submission.
    /// </summary>
    public static Compilation CreateScriptCompilation(
        string? assemblyName,
        SyntaxTree syntaxTree,
        MetadataReference[]? references = null,
        CompilationOptions? options = null,
        Compilation? previousScriptCompilation = null,
        MetadataReference? previousScriptCompilationReference = null)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        if (previousScriptCompilation is { IsSubmission: false })
            throw new ArgumentException("The previous compilation must be a script submission.", nameof(previousScriptCompilation));

        if (previousScriptCompilation is null && previousScriptCompilationReference is not null)
            throw new ArgumentException("A previous submission reference requires a previous script compilation.", nameof(previousScriptCompilationReference));

        references = ResolveReferences(references ?? [], options);

        if (previousScriptCompilation is not null)
        {
            references = SubmissionCompilationState.AddPreviousReferences(
                references,
                previousScriptCompilation,
                previousScriptCompilationReference);
        }

        return new Compilation(
            assemblyName,
            [syntaxTree],
            [],
            references,
            [],
            options,
            scriptCompilationInfo: new ScriptCompilationInfo(
                previousScriptCompilation,
                previousScriptCompilationReference));
    }

    public Compilation AddSyntaxTrees(params SyntaxTree[] syntaxTrees)
    {
        return new Compilation(
            AssemblyName,
            _syntaxTrees.Concat(syntaxTrees).ToArray(),
            _macroSyntaxTrees,
            _references,
            _macroReferences,
            Options,
            _generatorDiagnostics,
            ScriptCompilationInfo);
    }

    /// <summary>
    /// Adds ordinary source trees and automatically moves direct macro
    /// declarations and declarations marked with <see cref="LocalMacroAttribute"/>
    /// into the local macro partition.
    /// </summary>
    public Compilation AddSyntaxTreesWithLocalMacros(params SyntaxTree[] syntaxTrees)
    {
        var localMacroTrees = new List<SyntaxTree>();
        var consumerTrees = new List<SyntaxTree>();
        var hasDeclarationPartition = false;
        foreach (var syntaxTree in syntaxTrees)
        {
            var partition = LocalMacroSyntaxClassifier.Partition(syntaxTree);
            if (partition.ConsumerTree is not null)
                consumerTrees.Add(partition.ConsumerTree);
            if (partition.MacroTree is not null)
                localMacroTrees.Add(partition.MacroTree);
            if (partition.ConsumerTree is not null && partition.MacroTree is not null)
                hasDeclarationPartition = true;
        }

        return new Compilation(
            AssemblyName,
            _syntaxTrees.Concat(consumerTrees).ToArray(),
            _macroSyntaxTrees.Concat(localMacroTrees).ToArray(),
            hasDeclarationPartition ? EnsureMacroContractsReference(_references) : _references,
            _macroReferences,
            Options,
            _generatorDiagnostics,
            ScriptCompilationInfo);
    }

    /// <summary>
    /// Adds source trees to the compile-time-only local macro partition.
    /// </summary>
    /// <remarks>
    /// The partition is compiled and activated in memory before consumer macro
    /// invocations are bound. Its declarations are not emitted into the
    /// consumer assembly.
    /// </remarks>
    public Compilation AddMacroSyntaxTrees(params SyntaxTree[] syntaxTrees)
    {
        return new Compilation(
            AssemblyName,
            _syntaxTrees,
            _macroSyntaxTrees.Concat(syntaxTrees).ToArray(),
            _references,
            _macroReferences,
            Options,
            _generatorDiagnostics,
            ScriptCompilationInfo);
    }

    internal Compilation WithGeneratorDiagnostics(ImmutableArray<Diagnostic> diagnostics)
        => new(AssemblyName, _syntaxTrees, _macroSyntaxTrees, _references, _macroReferences, Options, diagnostics, ScriptCompilationInfo);

    public Compilation AddReferences(params MetadataReference[] references)
    {
        return new Compilation(
            AssemblyName,
            _syntaxTrees,
            _macroSyntaxTrees,
            _references.Concat(references).ToArray(),
            _macroReferences,
            Options,
            _generatorDiagnostics,
            ScriptCompilationInfo);
    }

    public Compilation AddMacroReferences(params MacroReference[] macroReferences)
    {
        return new Compilation(AssemblyName, _syntaxTrees, _macroSyntaxTrees, _references,
            [.. _macroReferences, .. macroReferences], Options, _generatorDiagnostics, ScriptCompilationInfo);
    }

    public Compilation WithAssemblyName(string? assemblyName)
    {
        return new Compilation(assemblyName, _syntaxTrees, _macroSyntaxTrees, _references, _macroReferences, Options, _generatorDiagnostics, ScriptCompilationInfo);
    }

    private static void ValidateScriptCompilation(
        IReadOnlyList<SyntaxTree> syntaxTrees,
        ScriptCompilationInfo scriptCompilationInfo)
    {
        if (syntaxTrees.Count(static tree =>
                tree.Options.Kind is SourceCodeKind.Script or SourceCodeKind.Interactive) != 1)
        {
            throw new ArgumentException(
                "A script compilation must contain exactly one script or interactive syntax tree.",
                nameof(syntaxTrees));
        }

        if (scriptCompilationInfo.PreviousScriptCompilation is { IsSubmission: false })
            throw new ArgumentException("The previous compilation must be a script submission.", nameof(scriptCompilationInfo));
    }

    internal ImmutableArray<Symbol> GetPreviousSubmissionDeclarations()
        => IsSubmission ? SubmissionState.GetPreviousDeclarations() : ImmutableArray<Symbol>.Empty;

    internal bool TryGetSubmissionVariable(LocalSymbol local, out SubmissionVariableSymbol variable)
    {
        if (!IsSubmission)
        {
            variable = null!;
            return false;
        }

        return SubmissionState.TryGetVariable(local, out variable);
    }

    internal int SubmissionVariableCount
        => SubmissionState.VariableCount;

    internal bool IsPreviousSubmissionAssembly(AssemblySymbol? assembly)
    {
        return IsSubmission && SubmissionState.IsPreviousAssembly(assembly);
    }

    public MetadataReference ToMetadataReference() => new CompilationReference(this);

    internal void AdoptIncrementalReuseFrom(Compilation previousCompilation)
    {
        if (TryAdoptDeclarationReuseFrom(previousCompilation))
            AdoptMetadataReuseFrom(previousCompilation);
    }

    internal bool TryAdoptDeclarationReuseFrom(Compilation previousCompilation)
    {
        ArgumentNullException.ThrowIfNull(previousCompilation);

        if (ReferenceEquals(this, previousCompilation)
            || Options.TargetPlatform != previousCompilation.Options.TargetPlatform
            || Options.MetadataImportOptions != previousCompilation.Options.MetadataImportOptions
            || Options.RuntimeIterationContract != previousCompilation.Options.RuntimeIterationContract
            || Options.RuntimePropagationContract != previousCompilation.Options.RuntimePropagationContract
            || Options.RuntimeDisposalContract != previousCompilation.Options.RuntimeDisposalContract
            || Options.TargetCoreAssemblyName != previousCompilation.Options.TargetCoreAssemblyName)
            return false;

        // Never retain an earlier compilation or queue reuse after publication.
        if (Volatile.Read(ref previousCompilation._declarationTable) is { } previous)
        {
            lock (_declarationTableGate)
            {
                if (_declarationTable is null)
                    _previousDeclarationTableForReuse = previous;
            }
        }

        return true;
    }

    private void AdoptMetadataReuseFrom(Compilation previousCompilation)
    {
        if (previousCompilation.setup)
        {
            _target.AdoptMetadataReuseFrom(previousCompilation._target);
        }
    }

    internal void EnsureSetup()
    {
        if (setup)
            return;

        var currentThreadId = Environment.CurrentManagedThreadId;
        if (isSettingUp && _setupThreadId == currentThreadId)
            return;

        lock (_setupLock)
        {
            while (isSettingUp && _setupThreadId != currentThreadId)
                Monitor.Wait(_setupLock);

            if (setup || isSettingUp)
                return;

            isSettingUp = true;
            _setupThreadId = currentThreadId;

            try
            {
                Setup();
                setup = true;
            }
            finally
            {
                _setupThreadId = 0;
                isSettingUp = false;
                Monitor.PulseAll(_setupLock);
            }
        }
    }

    private void Setup()
    {
        _target.BeginSetup();
        _semanticDataLoader = _target.InitializeSemanticData();

        foreach (var metadataReference in References)
        {
            GetAssemblyOrModuleSymbol(metadataReference);
        }

        BinderFactory = new BinderFactory(this);

        var assemblyDeclaringSyntaxReferences = SyntaxTrees
            .Select(static tree => tree.GetRoot().GetReference())
            .ToArray();

        Assembly = new SourceAssemblySymbol(this, AssemblyName, assemblyDeclaringSyntaxReferences);

        Module = new SourceModuleSymbol(AssemblyName, (SourceAssemblySymbol)Assembly, _metadataReferenceSymbols.Values, [], assemblyDeclaringSyntaxReferences);

        SourceGlobalNamespace = (SourceNamespaceSymbol)Module.GlobalNamespace;
        var requiresLocalMacroActivation = RequiresLocalMacroActivation();
        if (!requiresLocalMacroActivation)
            PrepareLocalMacroSignatures();
        var localMacroReference = requiresLocalMacroActivation
            ? CompileLocalMacroPartition()
            : null;
        _activeMacroReferences = GetActiveMacroReferences(localMacroReference);
        _macroRegistry = MacroRegistry.Create(_activeMacroReferences);
        foreach (var macroNamespace in _macroRegistry.Namespaces)
            GetOrCreateNamespaceSymbol(macroNamespace);

        InitializeTopLevelPrograms();
    }

    internal ImmutableArray<MacroReference> GetActiveMacroReferences(MacroReference? localMacroReference)
    {
        ImmutableArray<MacroReference>.Builder? references = null;
        HashSet<string>? assemblyPaths = null;
        foreach (var reference in _macroReferences)
        {
            references ??= ImmutableArray.CreateBuilder<MacroReference>();
            references.Add(reference);
            if (Path.IsPathFullyQualified(reference.Display))
            {
                assemblyPaths ??= new HashSet<string>(StringComparer.OrdinalIgnoreCase);
                assemblyPaths.Add(Path.GetFullPath(reference.Display));
            }
        }

        foreach (var reference in _references)
        {
            if (reference is not PortableExecutableReference file || string.IsNullOrWhiteSpace(file.FilePath))
                continue;

            var path = Path.GetFullPath(file.FilePath);
            if (assemblyPaths?.Contains(path) == true || !File.Exists(path) ||
                !MacroAssemblyMetadata.HasCompilerPluginMarker(path))
            {
                continue;
            }

            references ??= ImmutableArray.CreateBuilder<MacroReference>();
            references.Add(MacroReference.CreateFromFile(path));
            assemblyPaths ??= new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            assemblyPaths.Add(path);
        }

        if (localMacroReference is not null)
        {
            references ??= ImmutableArray.CreateBuilder<MacroReference>();
            references.Add(localMacroReference);
        }

        return references?.ToImmutable() ?? ImmutableArray<MacroReference>.Empty;
    }

    private DeclarationTable EnsureDeclarationTableCreated()
    {
        lock (_declarationTableGate)
        {
            if (_declarationTable is { } existing)
                return existing;

            var table = new DeclarationTable(SyntaxTrees, _previousDeclarationTableForReuse);
            _previousDeclarationTableForReuse = null;
            Volatile.Write(ref _declarationTable, table);
            return table;
        }
    }

    internal MacroRegistry GetMacroRegistry()
    {
        EnsureSetup();
        return _macroRegistry ??= MacroRegistry.Create(
            _activeMacroReferences.IsDefault ? _macroReferences : _activeMacroReferences);
    }

    private bool TryGetVisibleValueScopeDeclarations(
        SyntaxTree syntaxTree,
        VisibleValueScopeKey key,
        out ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
    {
        declarations = default;
        return _descriptorState.VisibleValueScopeDeclarations.TryGetValue(syntaxTree, out var scopes) &&
               scopes.TryGetValue(key, out declarations);
    }

    private bool TryGetVisibleValueScopeDeclarations(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
    {
        declarations = default;
        return _descriptorState.VisibleValueScopeDeclarationsByOwner.TryGetValue(syntaxTree, out var scopes) &&
               scopes.TryGetValue(key, out declarations);
    }


    private bool TryGetNodeInterestSymbolDescriptor(
        SyntaxTree syntaxTree,
        NodeInterestSymbolKey key,
        out NodeInterestSymbolDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.NodeInterestSymbolDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetNodeInterestSymbolDescriptor(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out NodeInterestSymbolDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.NodeInterestSymbolDescriptorsByOwner.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetContextualBindingRootDescriptor(
        SyntaxTree syntaxTree,
        ContextualBindingRootKey key,
        out ContextualBindingRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.ContextualBindingRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetContextualBindingRootDescriptor(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out ContextualBindingRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.ContextualBindingRootDescriptorsByOwner.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetInterestBindingRootDescriptor(
        SyntaxTree syntaxTree,
        InterestBindingRootKey key,
        out InterestBindingRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.InterestBindingRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetInterestBindingRootDescriptor(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out InterestBindingRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.InterestBindingRootDescriptorsByOwner.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetExecutableOwnerDescriptor(
        SyntaxTree syntaxTree,
        ExecutableOwnerKey key,
        out ExecutableOwnerDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.ExecutableOwnerDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetFunctionExpressionRebindRootDescriptor(
        SyntaxTree syntaxTree,
        FunctionExpressionRebindRootKey key,
        out FunctionExpressionRebindRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.FunctionExpressionRebindRootDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetFunctionExpressionRebindRootDescriptor(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out FunctionExpressionRebindRootDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.FunctionExpressionRebindRootDescriptorsByOwner.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetBinderParentAnchorDescriptor(
        SyntaxTree syntaxTree,
        BinderParentAnchorKey key,
        out BinderParentAnchorDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.BinderParentAnchorDescriptors.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    private bool TryGetBinderParentAnchorDescriptor(
        SyntaxTree syntaxTree,
        OwnerRelativeDescriptorKey key,
        out BinderParentAnchorDescriptor descriptor)
    {
        descriptor = default;
        return _descriptorState.BinderParentAnchorDescriptorsByOwner.TryGetValue(syntaxTree, out var descriptors) &&
               descriptors.TryGetValue(key, out descriptor);
    }

    internal static System.Reflection.AssemblyName ReadAssemblyNameFromMetadata(string path)
        => DotNetMetadataContextFactory.ReadAssemblyNameFromMetadata(path);

    private static bool IsReferenceAssemblyPath(string path)
    {
        var normalized = path.Replace('\\', '/');
        return normalized.Contains("/packs/", StringComparison.OrdinalIgnoreCase)
            && normalized.Contains("/ref/", StringComparison.OrdinalIgnoreCase);
    }

    internal ReflectionTypeLoader ReflectionTypeLoader => _target.ReflectionTypeLoader;

    private void InitializeTopLevelPrograms()
    {
        var createdForBindableGlobals = false;

        foreach (var tree in SyntaxTrees)
        {
            if (tree is null)
                continue;

            if (tree.GetRoot() is not CompilationUnitSyntax compilationUnit)
                continue;

            var bindableGlobals = GetBindableGlobalStatements(compilationUnit);
            if (!bindableGlobals.Any())
                continue;

            if (HasTopLevelMainFunction(compilationUnit))
                continue;

            if (SyntaxTreeWithFileScopedCode is null)
                SyntaxTreeWithFileScopedCode = tree;

            var fileScopedNamespace = compilationUnit.Members
                .OfType<FileScopedNamespaceDeclarationSyntax>()
                .FirstOrDefault();

            SourceNamespaceSymbol targetNamespace = fileScopedNamespace is null
                ? SourceGlobalNamespace
                : GetOrCreateNamespaceSymbol(fileScopedNamespace.Name.ToValueString())?.AsSourceNamespace()
                    ?? SourceGlobalNamespace;

            GetOrCreateTopLevelProgram(compilationUnit, targetNamespace, bindableGlobals);
            createdForBindableGlobals = true;
        }

        if (createdForBindableGlobals)
            return;

        foreach (var tree in SyntaxTrees)
        {
            if (tree is null)
                continue;

            if (tree.GetRoot() is not CompilationUnitSyntax compilationUnit)
                continue;

            var bindableGlobals = GetBindableGlobalStatements(compilationUnit);
            if (bindableGlobals.Any() ||
                HasTopLevelMainFunction(compilationUnit) ||
                HasNonGlobalMembers(compilationUnit))
                continue;

            SyntaxTreeWithFileScopedCode ??= tree;
            GetOrCreateTopLevelProgram(compilationUnit, SourceGlobalNamespace, bindableGlobals);
            break;
        }

        static bool HasTopLevelMainFunction(CompilationUnitSyntax compilationUnit)
            => compilationUnit.DescendantNodes()
                .OfType<GlobalStatementSyntax>()
                .Any(static global =>
                    IsTopLevelFunctionMember(global) &&
                    global.Statement is FunctionStatementSyntax { Identifier.ValueText: "Main" });
    }

    internal (SynthesizedProgramClassSymbol Program, SynthesizedMainMethodSymbol Main, SynthesizedMainAsyncMethodSymbol? Async)
        GetOrCreateTopLevelProgram(
            CompilationUnitSyntax compilationUnit,
            SourceNamespaceSymbol targetNamespace,
            IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
    {
        if (_topLevelProgramMembers.TryGetValue(compilationUnit.SyntaxTree, out var existing))
        {
            return (existing.ProgramClass, existing.MainMethod!, existing.AsyncMainMethod);
        }

        var returnsInt = bindableGlobals.Any(static g => ContainsNonUnitReturnOutsideNestedFunctions(g.Statement));
        var requiresAsync = bindableGlobals.Any(static g => ContainsAwaitExpressionOutsideNestedFunctions(g.Statement));
        var containsExecutableCode = HasRunnableFileScopeCode(bindableGlobals);

        var programClass = new SynthesizedProgramClassSymbol(this, targetNamespace, [compilationUnit.GetLocation()], [compilationUnit.GetReference()]);

        SynthesizedMainAsyncMethodSymbol? asyncImplementation = null;
        if (requiresAsync)
        {
            asyncImplementation = new SynthesizedMainAsyncMethodSymbol(
                programClass,
                [compilationUnit.GetLocation()],
                [compilationUnit.GetReference()],
                returnsInt);
        }

        var mainMethod = new SynthesizedMainMethodSymbol(
            programClass,
            [compilationUnit.GetLocation()],
            [compilationUnit.GetReference()],
            containsExecutableCode,
            returnsInt,
            asyncImplementation);

        var members = new TopLevelProgramMembers(programClass);
        members.MainMethod = mainMethod;
        members.AsyncMainMethod = asyncImplementation;
        _topLevelProgramMembers[compilationUnit.SyntaxTree] = members;

        return (programClass, mainMethod, asyncImplementation);
    }

    internal SynthesizedNamespaceMembersClassSymbol GetOrCreateNamespaceMembersContainer(
        SourceNamespaceSymbol targetNamespace,
        SyntaxNode declaration)
    {
        var key = targetNamespace.IsGlobalNamespace ? string.Empty : targetNamespace.ToMetadataName();

        if (_namespaceMembersContainers.TryGetValue(key, out var existing))
        {
            if (!existing.DeclaringSyntaxReferences.Any(reference =>
                    reference.SyntaxTree == declaration.SyntaxTree &&
                    reference.Span == declaration.Span))
            {
                existing.AddDeclaration(declaration.GetLocation(), declaration.GetReference());
            }

            return existing;
        }

        var container = new SynthesizedNamespaceMembersClassSymbol(
            this,
            targetNamespace,
            [declaration.GetLocation()],
            [declaration.GetReference()],
            usesNativeMemberIdentity: Options.TargetPlatform == TargetPlatform.NeoCLR);

        _namespaceMembersContainers[key] = container;
        return container;
    }

    internal NamedTypeSymbol? GetNamespaceMembersContainer(NamespaceSymbol namespaceSymbol)
    {
        var sourceNamespace = namespaceSymbol.AsSourceNamespace();
        if (sourceNamespace is null)
            return null;

        var key = sourceNamespace.IsGlobalNamespace ? string.Empty : sourceNamespace.ToMetadataName();
        return _namespaceMembersContainers.TryGetValue(key, out var existing)
            ? existing
            : null;
    }

    internal ImmutableArray<Symbol> GetNamespaceMembers(
        NamespaceSymbol namespaceSymbol,
        string name,
        bool includeNamespaceMemberImports = true)
    {
        if (!includeNamespaceMemberImports)
            return ImmutableArray<Symbol>.Empty;

        var members = ImmutableArray.CreateBuilder<Symbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        if (namespaceSymbol is SourceNamespaceSymbol)
            namespaceSymbol = GetNamespaceSymbolCached(GetNamespaceMetadataName(namespaceSymbol)) ?? namespaceSymbol;
        foreach (var member in namespaceSymbol.GetMembers(name))
        {
            if ((member is MethodSymbol { IsStatic: true } or FieldSymbol { IsConst: true }) && member.ContainingType is null && seen.Add(member.GetLookupIdentityKey()))
                members.Add(member);
        }

        foreach (var container in GetNamespaceMemberContainers(namespaceSymbol))
        {
            foreach (var member in container.GetMembers(name))
            {
                if (!IsPromotableTopLevelContainerMember(container, member))
                    continue;

                if (seen.Add(member.GetLookupIdentityKey()))
                    members.Add(member);
            }
        }

        return members.ToImmutable();
    }

    internal ImmutableArray<Symbol> GetNamespaceMembers(
        NamespaceSymbol namespaceSymbol,
        bool includeNamespaceMemberImports = true)
    {
        if (!includeNamespaceMemberImports)
            return ImmutableArray<Symbol>.Empty;

        var members = ImmutableArray.CreateBuilder<Symbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        if (namespaceSymbol is SourceNamespaceSymbol)
            namespaceSymbol = GetNamespaceSymbolCached(GetNamespaceMetadataName(namespaceSymbol)) ?? namespaceSymbol;
        foreach (var member in namespaceSymbol.GetMembers())
        {
            if ((member is MethodSymbol { IsStatic: true } or FieldSymbol { IsConst: true }) && member.ContainingType is null && seen.Add(member.GetLookupIdentityKey()))
                members.Add(member);
        }

        foreach (var container in GetNamespaceMemberContainers(namespaceSymbol))
        {
            foreach (var member in container.GetMembers())
            {
                if (!IsPromotableTopLevelContainerMember(container, member))
                    continue;

                if (seen.Add(member.GetLookupIdentityKey()))
                    members.Add(member);
            }
        }

        return members.ToImmutable();
    }

    internal ImmutableArray<FunctionStatementSyntax> GetNamespaceFunctionDeclarations(NamespaceSymbol namespaceSymbol, string name)
    {
        if (string.IsNullOrEmpty(name))
            return ImmutableArray<FunctionStatementSyntax>.Empty;

        return SourceDeclarationIndex.GetNamespaceFunctions(GetNamespaceMetadataName(namespaceSymbol), name);
    }

    internal void DeclareIndexedSourceNamespace(NamespaceSymbol? parent, string name)
    {
        var parentName = parent is null ? string.Empty : GetNamespaceMetadataName(parent);
        var metadataName = string.IsNullOrEmpty(parentName) ? name : parentName + "." + name;
        if (SourceDeclarationIndex.ContainsNamespace(metadataName))
            GetOrCreateNamespaceSymbol(metadataName);
    }

    internal void EnsureSourceExtensionScopeDeclared(NamespaceSymbol namespaceSymbol)
    {
        // Extension lookup enumerates candidates, so type shells alone are not
        // enough. Declare signatures in files with extension candidates in this namespace
        // without forcing compilation-wide completion or executable body binding.
        foreach (var tree in SourceDeclarationIndex.GetNamespaceExtensionDeclarationTrees(GetNamespaceMetadataName(namespaceSymbol)))
        {
            if (TryGetSemanticModelForDeclarationBinding(tree, out var model))
                model.EnsureMemberSignaturesDeclared();
        }
    }

    internal bool TryDeclareIndexedSourceType(
        NamespaceSymbol? namespaceSymbol,
        string name,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamedTypeSymbol? type,
        int? arity = null)
    {
        type = null;
        var namespaceMetadataName = namespaceSymbol is null
            ? string.Empty
            : GetNamespaceMetadataName(namespaceSymbol);

        foreach (var declaration in SourceDeclarationIndex.GetNamespaceTypes(namespaceMetadataName, name))
        {
            if (!TryGetSemanticModelForDeclarationBinding(declaration.SyntaxTree, out var model) ||
                !model.TryDeclareAvailableSourceTypeSymbol(declaration, out var declaredType) ||
                (arity.HasValue && declaredType.Arity != arity.Value))
            {
                continue;
            }

            // Type lookup must not bind unrelated member signatures: resolving a
            // parameter type can otherwise re-enter override binding while the
            // original method signature is still being constructed.
            type = declaredType;
            return true;
        }

        return false;
    }

    internal bool IsNamespaceMemberContainer(NamedTypeSymbol type)
    {
        if (type is SynthesizedNamespaceMembersClassSymbol)
            return true;

        if (HasTopLevelAttributeSyntax(type))
            return true;

        return type is INamespaceMemberContainer { IsNamespaceMemberContainer: true };
    }

    private IEnumerable<NamedTypeSymbol> GetNamespaceMemberContainers(NamespaceSymbol namespaceSymbol)
    {
        // Qualified lookup can arrive through a source-only namespace when this
        // compilation extends a namespace also present in referenced assemblies.
        // Namespace functions/constants must see the same merged namespace as imports.
        if (namespaceSymbol is SourceNamespaceSymbol)
            namespaceSymbol = GetNamespaceSymbolCached(GetNamespaceMetadataName(namespaceSymbol)) ?? namespaceSymbol;
        HashSet<NamedTypeSymbol>? seen = null;

        if (GetNamespaceMembersContainer(namespaceSymbol) is { } synthesizedContainer)
        {
            seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default) { synthesizedContainer };
            yield return synthesizedContainer;
        }

        foreach (var type in namespaceSymbol.GetMembers().OfType<NamedTypeSymbol>())
        {
            // Ordinary types cannot contribute namespace members. Do not compute
            // their recursive symbol hashes or retain them in the duplicate set.
            if (!IsNamespaceMemberContainer(type))
                continue;

            seen ??= new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
            if (seen.Add(type))
                yield return type;
        }
    }

    private static bool IsPromotableTopLevelContainerMember(NamedTypeSymbol container, Symbol member)
        => container is SynthesizedNamespaceMembersClassSymbol || member.IsStatic;

    private static string GetNamespaceMetadataName(NamespaceSymbol namespaceSymbol)
        => namespaceSymbol.IsGlobalNamespace ? string.Empty : namespaceSymbol.ToMetadataName();

    private static bool HasTopLevelAttributeSyntax(NamedTypeSymbol type)
    {
        foreach (var reference in type.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not BaseTypeDeclarationSyntax typeDeclaration)
                continue;

            foreach (var attribute in typeDeclaration.AttributeLists.SelectMany(static list => list.Attributes))
            {
                if (IsTopLevelAttributeName(GetSimpleAttributeName(attribute.Name)))
                    return true;
            }
        }

        return false;
    }

    private static string GetSimpleAttributeName(NameSyntax name)
        => name switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            GenericNameSyntax generic => generic.Identifier.ValueText,
            QualifiedNameSyntax qualified => GetSimpleAttributeName(qualified.Right),
            _ => name.ToString()
        };

    private static bool IsTopLevelAttributeName(string? name)
        => string.Equals(name, "TopLevel", StringComparison.Ordinal) ||
           string.Equals(name, "TopLevelAttribute", StringComparison.Ordinal);

    internal IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(CompilationUnitSyntax compilationUnit)
    {
        var syntaxTree = compilationUnit.SyntaxTree;
        var globals = syntaxTree is null
            ? CollectBindableGlobalStatementsCore(compilationUnit)
            : _bindableGlobalStatementsCache.GetOrAdd(
                syntaxTree,
                static (_, root) => CollectBindableGlobalStatementsCore(root),
                compilationUnit);

        return globals
            .Where(global => !IsDeclarationOnlyMacroCarrier(global))
            .ToImmutableArray();
    }

    private bool IsDeclarationOnlyMacroCarrier(GlobalStatementSyntax global)
    {
        if (global.Statement is not ExpressionStatementSyntax
            {
                Expression: FreestandingMacroExpressionSyntax expression
            } ||
            !FreestandingMacroInvocation.TryCreate(expression, out var invocation) ||
            !invocation.TryGetMacroName(out var macroName) ||
            !GetMacroRegistry().TryResolveFreestandingMacro(
                this,
                expression,
                macroName,
                out var macro,
                out var isAmbiguous) ||
            isAmbiguous)
        {
            return false;
        }

        var targets = macro.Descriptor.InvocationTargets;
        return targets.HasFlag(MacroInvocationTargets.NamespaceMember) &&
            (targets & (MacroInvocationTargets.Expression | MacroInvocationTargets.Statement)) == 0;
    }

    internal bool HasRunnableFileScopeCode(CompilationUnitSyntax compilationUnit)
        => HasRunnableFileScopeCode(GetBindableGlobalStatements(compilationUnit));

    internal static bool IsBindableGlobalStatement(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax
            && globalStatement.Statement is not FunctionStatementSyntax;

    internal static bool IsTopLevelFunctionMember(GlobalStatementSyntax globalStatement)
        => globalStatement.Parent is CompilationUnitSyntax or FileScopedNamespaceDeclarationSyntax or NamespaceDeclarationSyntax
            && globalStatement.Statement is FunctionStatementSyntax;

    internal bool IsFileScopeLocalFunction(GlobalStatementSyntax globalStatement)
        => !IsSubmission &&
           globalStatement.Ancestors().OfType<CompilationUnitSyntax>().FirstOrDefault() is { } compilationUnit &&
           HasRunnableFileScopeCode(compilationUnit);

    private static bool HasRunnableFileScopeCode(IReadOnlyList<GlobalStatementSyntax> bindableGlobals)
    {
        var hasTopLevelMainFunction = false;
        var hasExecutableStatement = false;

        foreach (var global in bindableGlobals)
        {
            if (global.Statement is FunctionStatementSyntax { Identifier.ValueText: "Main" })
                hasTopLevelMainFunction = true;
            else if (global.Statement is not FunctionStatementSyntax)
                hasExecutableStatement = true;
        }

        return !hasTopLevelMainFunction && hasExecutableStatement;
    }

    private static ImmutableArray<GlobalStatementSyntax> CollectBindableGlobalStatementsCore(CompilationUnitSyntax compilationUnit)
    {
        var builder = ImmutableArray.CreateBuilder<GlobalStatementSyntax>();

        foreach (var global in compilationUnit.DescendantNodes().OfType<GlobalStatementSyntax>())
        {
            if (IsBindableGlobalStatement(global))
                builder.Add(global);
        }

        return builder.ToImmutable();
    }

    internal bool HasNonGlobalMembers(CompilationUnitSyntax compilationUnit)
    {
        var syntaxTree = compilationUnit.SyntaxTree;
        if (syntaxTree is null)
            return HasNonGlobalMembersCore(compilationUnit);

        return _hasNonGlobalMembersCache.GetOrAdd(
            syntaxTree,
            static (_, root) => HasNonGlobalMembersCore(root),
            compilationUnit);
    }

    private static bool HasNonGlobalMembersCore(CompilationUnitSyntax compilationUnit)
    {
        foreach (var member in compilationUnit.Members)
        {
            switch (member)
            {
                case GlobalStatementSyntax { Statement: FunctionStatementSyntax }:
                    return true;
                case GlobalStatementSyntax:
                    continue;
                case FileScopedNamespaceDeclarationSyntax fileScoped when ContainsOnlyGlobalStatements(fileScoped):
                    continue;
                default:
                    return true;
            }
        }

        return false;

        static bool ContainsOnlyGlobalStatements(FileScopedNamespaceDeclarationSyntax fileScoped)
        {
            foreach (var nested in fileScoped.Members)
            {
                if (nested is GlobalStatementSyntax { Statement: FunctionStatementSyntax })
                    return false;

                if (nested is not GlobalStatementSyntax)
                    return false;
            }

            return true;
        }
    }

    internal static bool ContainsAwaitExpressionOutsideNestedFunctions(StatementSyntax statement)
    {
        return ContainsAwaitExpressionOutsideNestedFunctions((SyntaxNode)statement);
    }

    internal static bool ContainsAwaitExpressionOutsideNestedFunctions(SyntaxNode node)
    {
        return ContainsAwaitExpressionOutsideNestedFunctionsCore(node);

        static bool ContainsAwaitExpressionOutsideNestedFunctionsCore(SyntaxNode current)
        {
            if (IsNestedFunctionBoundary(current))
                return false;

            if (current.Kind == SyntaxKind.AwaitExpression)
                return true;

            if (current is ForStatementSyntax forStatement &&
                forStatement.AwaitKeyword.Kind == SyntaxKind.AwaitKeyword)
            {
                return true;
            }

            foreach (var child in current.ChildNodes())
            {
                if (IsNestedFunctionBoundary(child))
                    continue;

                if (ContainsAwaitExpressionOutsideNestedFunctionsCore(child))
                    return true;
            }

            return false;
        }
    }

    internal static bool ContainsYieldOutsideNestedFunctions(SyntaxNode node)
    {
        return ContainsYieldOutsideNestedFunctionsCore(node);

        static bool ContainsYieldOutsideNestedFunctionsCore(SyntaxNode current)
        {
            if (IsNestedFunctionBoundary(current))
                return false;

            if (current is YieldStatementSyntax or YieldExpressionSyntax)
                return true;

            foreach (var child in current.ChildNodes())
            {
                if (IsNestedFunctionBoundary(child))
                    continue;

                if (ContainsYieldOutsideNestedFunctionsCore(child))
                    return true;
            }

            return false;
        }
    }

    internal static bool ContainsNonUnitReturnOutsideNestedFunctions(StatementSyntax statement)
    {
        return ContainsNonUnitReturnOutsideNestedFunctions((SyntaxNode)statement);

        static bool ContainsNonUnitReturnOutsideNestedFunctions(SyntaxNode node)
        {
            if (IsNestedFunctionBoundary(node))
                return false;

            if (node is ReturnStatementSyntax returnStatement)
            {
                if (returnStatement.Expression is null)
                    return false;

                // Explicit `return ()` keeps synthesized main as unit-returning.
                if (returnStatement.Expression is UnitExpressionSyntax)
                    return false;

                return true;
            }

            foreach (var child in node.ChildNodes())
            {
                if (IsNestedFunctionBoundary(child))
                    continue;

                if (ContainsNonUnitReturnOutsideNestedFunctions(child))
                    return true;
            }

            return false;
        }
    }

    private static bool IsNestedFunctionBoundary(SyntaxNode node)
        => node is FunctionStatementSyntax or FunctionExpressionSyntax;

    private sealed class TopLevelProgramMembers
    {
        public TopLevelProgramMembers(SynthesizedProgramClassSymbol programClass)
        {
            ProgramClass = programClass;
        }

        public SynthesizedProgramClassSymbol ProgramClass { get; }
        public SynthesizedMainMethodSymbol? MainMethod { get; set; }
        public SynthesizedMainAsyncMethodSymbol? AsyncMainMethod { get; set; }
    }

    internal NamedTypeSymbol? ResolveRuntimeUnitType()
    {
        if (Options.RuntimeUnitContract is not { } contract) return null;
        var selected = Options.TargetPlatform == TargetPlatform.NeoCLR && Assembly.Name == contract.AssemblyName
            ? Assembly.GetTypeByMetadataName(contract.TypeName)
            : ReferencedAssemblySymbols.FirstOrDefault(assembly => assembly.Name == contract.AssemblyName)?.GetTypeByMetadataName(contract.TypeName);
        // Source lookup can fall back to references while declaration shells are still
        // being created. Never cache that fallback as the selected unit representation.
        return selected?.ContainingAssembly?.Name == contract.AssemblyName ? selected : null;
    }

    private UnitTypeSymbol CreateUnitTypeSymbol()
    {
        var global = SourceGlobalNamespace;
        var system = global.LookupNamespace("System") as SourceNamespaceSymbol;

        if (system is null)
        {
            var declarations = SourceDeclarationIndex.GetNamespaceDeclarations("System");
            system = new SourceNamespaceSymbol((SourceModuleSymbol)Module, "System", Assembly, null, global,
                declarations.Select(declaration => declaration.GetLocation()).ToArray(),
                declarations.Select(declaration => declaration.GetReference()).ToArray());
            global.AddMember(system);
        }

        var selectedUnit = ResolveRuntimeUnitType();
        var unit = new UnitTypeSymbol(this, selectedUnit?.ContainingNamespace ?? system, selectedUnit);
        if (Options.RuntimeUnitContract is null)
            system.AddMember(unit);
        return unit;
    }

    internal readonly record struct VisibleValueScopeKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct VisibleValueDeclarationNodeDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct VisibleValueDeclarationDescriptor(string Name, int Start, VisibleValueDeclarationNodeDescriptor Declaration);
    internal readonly record struct VisibleValueDeclaration(string Name, int Start, SyntaxNode DeclarationNode);
    internal readonly record struct NodeInterestSymbolKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct NodeInterestSymbolDescriptor(TextSpan ReferencedSpan, SyntaxKind ReferencedKind);
    internal readonly record struct ContextualBindingRootKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct ContextualBindingRootDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct InterestBindingRootKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct InterestBindingRootDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct ExecutableOwnerKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct ExecutableOwnerDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct FunctionExpressionRebindRootKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct FunctionExpressionRebindRootDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct BinderParentAnchorKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct BinderParentAnchorDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct SemanticDiagnosticDescriptor(
        DiagnosticDescriptor Descriptor,
        int RelativeStart,
        int Length,
        DiagnosticSeverity Severity,
        bool IsSuppressed,
        ImmutableDictionary<string, string?> Properties,
        ImmutableArray<object?> MessageArgs);
    internal readonly record struct OwnerRelativeDescriptorKey(
        ExecutableOwnerDescriptor Owner,
        int RelativeStart,
        int Length,
        SyntaxKind Kind);
    internal readonly record struct MatchedExecutableOwner(
        SyntaxTree PreviousSyntaxTree,
        ExecutableOwnerDescriptor CurrentOwner,
        ExecutableOwnerDescriptor PreviousOwner);

    private static OwnerRelativeDescriptorKey CreateOwnerRelativeDescriptorKey(
        ExecutableOwnerDescriptor owner,
        SyntaxNode node,
        ExecutableOwnerDescriptor? ownerOverride = null)
    {
        var effectiveOwner = ownerOverride ?? owner;
        return new OwnerRelativeDescriptorKey(
            owner,
            node.Span.Start - effectiveOwner.Span.Start,
            node.Span.Length,
            node.Kind);
    }

    private static bool TryGetSyntaxOnlyExecutableOwnerDescriptor(
        SyntaxNode node,
        out ExecutableOwnerDescriptor descriptor)
    {
        var owner = node.AncestorsAndSelf().FirstOrDefault(static current =>
            current is FunctionExpressionSyntax
                or FunctionStatementSyntax
                or BaseMethodDeclarationSyntax
                or BaseConstructorDeclarationSyntax
                or ParameterlessConstructorDeclarationSyntax
                or AccessorDeclarationSyntax
                or PropertyDeclarationSyntax
                or EventDeclarationSyntax
                or GlobalStatementSyntax
                or CompilationUnitSyntax);

        if (owner is null)
        {
            descriptor = default;
            return false;
        }

        descriptor = new ExecutableOwnerDescriptor(owner.Span, owner.Kind);
        return true;
    }

    internal NamespaceSymbol? GetOrCreateNamespaceSymbol(string? ns)
    {
        // Internal binders bind source declarations. The merged global namespace is a
        // presentation/API view; returning it here makes source declaration lookup
        // depend on metadata namespace shape.
        if (ns is null)
            return SourceGlobalNamespace;

        var namespaceParts = ns.Split('.', StringSplitOptions.RemoveEmptyEntries);

        if (namespaceParts.Length == 0)
            return SourceGlobalNamespace;

        var currentSourceNamespace = SourceGlobalNamespace;

        foreach (var part in namespaceParts)
        {
            var nextSource = currentSourceNamespace
                .GetMembers(part)
                .OfType<SourceNamespaceSymbol>()
                .FirstOrDefault();

            if (nextSource is null)
            {
                var parentName = GetNamespaceMetadataName(currentSourceNamespace);
                var metadataName = string.IsNullOrEmpty(parentName) ? part : parentName + "." + part;
                var declarations = SourceDeclarationIndex.GetNamespaceDeclarations(metadataName);
                nextSource = new SourceNamespaceSymbol(
                    part,
                    currentSourceNamespace,
                    currentSourceNamespace,
                    declarations.Select(declaration => declaration.GetLocation()).ToArray(),
                    declarations.Select(declaration => declaration.GetReference()).ToArray());

                currentSourceNamespace.AddMember(nextSource);
                InvalidateNamespaceSymbolLookupCache();
            }

            currentSourceNamespace = nextSource;
        }

        return currentSourceNamespace;
    }

    /*
        internal NamespaceSymbol? GetOrCreateNamespaceSymbol(string? ns)
        {
            if (ns is null)
                return GlobalNamespace;

            var namespaceParts = ns.Split('.', StringSplitOptions.RemoveEmptyEntries);
            if (namespaceParts.Length == 0)
                return SourceGlobalNamespace;

            var currentSourceNamespace = SourceGlobalNamespace;

            foreach (var part in namespaceParts)
            {
                var next = currentSourceNamespace
                    .GetMembers(part)
                    .OfType<SourceNamespaceSymbol>()
                    .FirstOrDefault();

                if (next is null)
                {
                    next = new SourceNamespaceSymbol(
                        part,
                        currentSourceNamespace,
                        currentSourceNamespace,
                        [],
                        []);

                    currentSourceNamespace.AddMember(next);
                }

                currentSourceNamespace = next;
            }

            return currentSourceNamespace;
        }*/

    private void AnalyzeMemberDeclaration(SyntaxTree syntaxTree, Symbol declaringSymbol, MemberDeclarationSyntax memberDeclaration)
    {
        if (memberDeclaration is BaseNamespaceDeclarationSyntax namespaceDeclarationSyntax)
        {
            Location[] locations = [syntaxTree.GetLocation(namespaceDeclarationSyntax.Span)];

            SyntaxReference[] references = [namespaceDeclarationSyntax.GetReference()];

            var symbol = new SourceNamespaceSymbol(
                namespaceDeclarationSyntax.Name.ToValueString(), declaringSymbol, (NamespaceSymbol?)declaringSymbol,
                locations, references);

            foreach (var memberDeclaration2 in namespaceDeclarationSyntax.Members)
            {
                AnalyzeMemberDeclaration(syntaxTree, symbol, memberDeclaration2);
            }
        }
        else if (memberDeclaration is TypeDeclarationSyntax classDeclaration &&
                 classDeclaration is ClassDeclarationSyntax or StructDeclarationSyntax or RecordDeclarationSyntax)
        {
            Location[] locations = [syntaxTree.GetLocation(classDeclaration.Span)];

            SyntaxReference[] references = [classDeclaration.GetReference()];

            var containingType = declaringSymbol as NamedTypeSymbol;
            var containingNamespace = declaringSymbol switch
            {
                NamespaceSymbol ns => ns,
                NamedTypeSymbol type => type.ContainingNamespace,
                _ => null
            };

            var declaredTypeKind = classDeclaration.Keyword.Kind == SyntaxKind.StructKeyword
                ? TypeKind.Struct
                : TypeKind.Class;

            NamedTypeSymbol baseTypeSymbol = declaredTypeKind == TypeKind.Struct
                ? GetSpecialType(SpecialType.System_ValueType)
                : GetSpecialType(SpecialType.System_Object);
            ImmutableArray<NamedTypeSymbol> interfaceList = ImmutableArray<NamedTypeSymbol>.Empty;
            var baseList = classDeclaration switch
            {
                ClassDeclarationSyntax concreteClass => concreteClass.BaseList,
                RecordDeclarationSyntax concreteRecord => concreteRecord.BaseList,
                StructDeclarationSyntax concreteStruct => concreteStruct.BaseList,
                _ => null
            };
            var typeParameterList = classDeclaration switch
            {
                ClassDeclarationSyntax concreteClass => concreteClass.TypeParameterList,
                RecordDeclarationSyntax concreteRecord => concreteRecord.TypeParameterList,
                StructDeclarationSyntax concreteStruct => concreteStruct.TypeParameterList,
                _ => null
            };
            var constraintClauses = classDeclaration switch
            {
                ClassDeclarationSyntax concreteClass => concreteClass.ConstraintClauses,
                RecordDeclarationSyntax concreteRecord => concreteRecord.ConstraintClauses,
                StructDeclarationSyntax concreteStruct => concreteStruct.ConstraintClauses,
                _ => SyntaxList<TypeParameterConstraintClauseSyntax>.Empty
            };

            if (baseList is not null)
            {
                var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
                foreach (var t in baseList.Types)
                {
                    if (ResolveSimpleType(t.Type, declaringSymbol) is NamedTypeSymbol resolved)
                    {
                        if (resolved.TypeKind == TypeKind.Interface)
                            builder.Add(resolved);
                        else
                            baseTypeSymbol = resolved;
                    }
                }

                if (builder.Count > 0)
                    interfaceList = builder.ToImmutable();
            }

            var isStatic = classDeclaration.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
            var isAbstract = isStatic || classDeclaration.Modifiers.Any(m => m.Kind == SyntaxKind.AbstractKeyword);
            var isSealed = isStatic || (!classDeclaration.Modifiers.Any(m => m.Kind == SyntaxKind.OpenKeyword) && !isAbstract);
            var typeAccessibility = AccessibilityUtilities.DetermineAccessibility(
                classDeclaration.Modifiers,
                AccessibilityUtilities.GetDefaultTypeAccessibility(declaringSymbol));

            var symbol = new SourceNamedTypeSymbol(
                classDeclaration.Identifier.ValueText,
                baseTypeSymbol,
                declaredTypeKind,
                declaringSymbol,
                containingType,
                containingNamespace,
                locations,
                references,
                isSealed,
                isAbstract,
                isStatic,
                declaredAccessibility: typeAccessibility);

            InitializeTypeParameters(symbol, typeParameterList, constraintClauses, syntaxTree);

            if (!interfaceList.IsDefaultOrEmpty)
                symbol.SetInterfaces(interfaceList);

            foreach (var memberDeclaration2 in classDeclaration.Members)
            {
                AnalyzeMemberDeclaration(syntaxTree, symbol, memberDeclaration2);
            }

            static NamedTypeSymbol? ResolveSimpleType(TypeSyntax typeSyntax, Symbol container)
            {
                if (typeSyntax is IdentifierNameSyntax id)
                {
                    return (container switch
                    {
                        NamespaceSymbol ns => ns.LookupType(id.Identifier.ValueText),
                        NamedTypeSymbol nt => nt.ContainingNamespace.LookupType(id.Identifier.ValueText),
                        _ => null
                    }) as NamedTypeSymbol;
                }

                return null;
            }
        }
        else if (memberDeclaration is InterfaceDeclarationSyntax interfaceDeclaration)
        {
            Location[] locations = [syntaxTree.GetLocation(interfaceDeclaration.Span)];

            SyntaxReference[] references = [interfaceDeclaration.GetReference()];

            var containingType = declaringSymbol as NamedTypeSymbol;
            var containingNamespace = declaringSymbol switch
            {
                NamespaceSymbol ns => ns,
                NamedTypeSymbol type => type.ContainingNamespace,
                _ => null
            };

            var symbol = new SourceNamedTypeSymbol(
                interfaceDeclaration.Identifier.ValueText,
                GetSpecialType(SpecialType.System_Object),
                TypeKind.Interface,
                declaringSymbol,
                containingType,
                containingNamespace,
                locations,
                references,
                true,
                isAbstract: true,
                declaredAccessibility: AccessibilityUtilities.DetermineAccessibility(
                    interfaceDeclaration.Modifiers,
                    AccessibilityUtilities.GetDefaultTypeAccessibility(declaringSymbol)));

            InitializeTypeParameters(symbol, interfaceDeclaration.TypeParameterList, interfaceDeclaration.ConstraintClauses, syntaxTree);

            foreach (var memberDeclaration2 in interfaceDeclaration.Members)
            {
                AnalyzeMemberDeclaration(syntaxTree, symbol, memberDeclaration2);
            }
        }
        else if (memberDeclaration is ExtensionDeclarationSyntax extensionDeclaration)
        {
            Location[] locations = [syntaxTree.GetLocation(extensionDeclaration.Span)];

            SyntaxReference[] references = [extensionDeclaration.GetReference()];

            var containingType = declaringSymbol as NamedTypeSymbol;
            var containingNamespace = declaringSymbol switch
            {
                NamespaceSymbol ns => ns,
                NamedTypeSymbol type => type.ContainingNamespace,
                _ => null
            };

            var baseTypeSymbol = GetSpecialType(SpecialType.System_Object);

            var extensionAccessibility = AccessibilityUtilities.DetermineAccessibility(
                extensionDeclaration.Modifiers,
                AccessibilityUtilities.GetDefaultTypeAccessibility(declaringSymbol));

            var symbol = new SourceNamedTypeSymbol(
                extensionDeclaration.Identifier.ValueText,
                baseTypeSymbol!,
                TypeKind.Class,
                declaringSymbol,
                containingType,
                containingNamespace,
                locations,
                references,
                isSealed: true,
                isAbstract: true,
                declaredAccessibility: extensionAccessibility);

            symbol.MarkAsExtensionContainer();

            InitializeTypeParameters(symbol, extensionDeclaration.TypeParameterList, extensionDeclaration.ConstraintClauses, syntaxTree);

            foreach (var memberDeclaration2 in extensionDeclaration.Members)
            {
                AnalyzeMemberDeclaration(syntaxTree, symbol, memberDeclaration2);
            }
        }
        else if (memberDeclaration is DelegateDeclarationSyntax delegateDeclaration)
        {
            Location[] locations = [syntaxTree.GetLocation(delegateDeclaration.Span)];
            SyntaxReference[] references = [delegateDeclaration.GetReference()];

            var containingType = declaringSymbol as NamedTypeSymbol;
            var containingNamespace = declaringSymbol switch
            {
                NamespaceSymbol ns => ns,
                NamedTypeSymbol type => type.ContainingNamespace,
                _ => null
            };

            var baseTypeSymbol = GetSpecialType(SpecialType.System_MulticastDelegate);

            var typeAccessibility = AccessibilityUtilities.DetermineAccessibility(
                delegateDeclaration.Modifiers,
                AccessibilityUtilities.GetDefaultTypeAccessibility(declaringSymbol));

            var symbol = new SourceNamedTypeSymbol(
                delegateDeclaration.Identifier.ValueText,
                baseTypeSymbol,
                TypeKind.Delegate,
                declaringSymbol,
                containingType,
                containingNamespace,
                locations,
                references,
                isSealed: true,
                isAbstract: true,
                isStatic: false,
                declaredAccessibility: typeAccessibility);

            InitializeTypeParameters(symbol, delegateDeclaration.TypeParameterList, delegateDeclaration.ConstraintClauses, syntaxTree);

            // .ctor(object, IntPtr)
            var ctorParameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(2);
            ctorParameters.Add(new SourceParameterSymbol(
                "object",
                GetSpecialType(SpecialType.System_Object),
                symbol,
                symbol,
                symbol.ContainingNamespace,
                locations,
                references,
                RefKind.None));
            ctorParameters.Add(new SourceParameterSymbol(
                "method",
                GetSpecialType(SpecialType.System_IntPtr),
                symbol,
                symbol,
                symbol.ContainingNamespace,
                locations,
                references,
                RefKind.None));

            _ = new SourceMethodSymbol(
                ".ctor",
                GetSpecialType(SpecialType.System_Unit),
                ctorParameters.MoveToImmutable(),
                symbol,
                symbol,
                symbol.ContainingNamespace,
                locations,
                references,
                isStatic: false,
                methodKind: MethodKind.Constructor,
                declaredAccessibility: Accessibility.Public);

            // Invoke
            var returnType = delegateDeclaration.ReturnType is null
                ? GetSpecialType(SpecialType.System_Unit)
                : ResolveTypeSyntax(delegateDeclaration.ReturnType.Type, symbol);

            var invokeParameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(delegateDeclaration.ParameterList.Parameters.Count);
            foreach (var p in delegateDeclaration.ParameterList.Parameters)
            {
                var typeSyntax = p.TypeAnnotation!.Type;
                var refKind = ParameterSyntaxUtilities.GetRefKind(p);

                var boundTypeSyntax = refKind.IsByRef && typeSyntax is ByRefTypeSyntax byRefType
                    ? byRefType.ElementType
                    : typeSyntax;
                var pType = ResolveTypeSyntax(boundTypeSyntax, symbol);

                invokeParameters.Add(new SourceParameterSymbol(
                    p.Identifier.ValueText,
                    pType,
                    symbol,
                    symbol,
                    symbol.ContainingNamespace,
                    locations,
                    references,
                    refKind));
            }

            _ = new SourceMethodSymbol(
                "Invoke",
                returnType,
                invokeParameters.MoveToImmutable(),
                symbol,
                symbol,
                symbol.ContainingNamespace,
                locations,
                references,
                isStatic: false,
                declaredAccessibility: Accessibility.Public);
        }
        else if (memberDeclaration is MethodDeclarationSyntax methodDeclaration)
        {
            Location[] locations = [syntaxTree.GetLocation(methodDeclaration.Span)];

            SyntaxReference[] references = [methodDeclaration.GetReference()];

            var containingType = declaringSymbol as NamedTypeSymbol;
            var containingNamespace = declaringSymbol switch
            {
                NamespaceSymbol ns => ns,
                NamedTypeSymbol type => type.ContainingNamespace,
                _ => null
            };

            var returnType = GetSpecialType(SpecialType.System_Unit);
            var isStatic = methodDeclaration.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
            var declaredInExtension = declaringSymbol is SourceNamedTypeSymbol { IsExtensionDeclaration: true };
            if (declaredInExtension)
                isStatic = true;
            var defaultAccessibility = containingType is not null
                ? Accessibility.Public
                : Accessibility.Internal;
            var methodAccessibility = AccessibilityUtilities.DetermineAccessibility(
                methodDeclaration.Modifiers,
                defaultAccessibility);

            var methodSymbol = new SourceMethodSymbol(
                methodDeclaration.Identifier.ValueText, returnType,
                ImmutableArray<SourceParameterSymbol>.Empty,
                declaringSymbol,
                containingType,
                containingNamespace,
                locations, references,
                isStatic: isStatic,
                declaredAccessibility: methodAccessibility);

            if (declaredInExtension)
                methodSymbol.MarkDeclaredInExtension();
        }
    }

    internal bool IsRuntimeArrayShape(NamedTypeSymbol definition)
    {
        var contract = Options.RuntimeIterationContract;
        return contract?.ArrayShapeTypeName is { } name &&
            definition is { TypeKind: TypeKind.Class, Arity: 1, ContainingType: null } &&
            definition.ContainingAssembly?.Name == contract.AssemblyName &&
            SymbolEqualityComparer.Default.Equals(definition.OriginalDefinition,
                GetTypeByMetadataName(name));
    }

    public TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank = 1, int? fixedLength = null)
    {
        var ns = SymbolLookup.GetNamespace("System");
        return new ArrayTypeSymbolImplementation(GetSpecialType(SpecialType.System_Array), elementType, ns, null, ns, [], rank, fixedLength);
    }

    /// <summary>
    /// Creates a normalized semantic intersection, or returns its sole remaining
    /// constituent. This does not select a runtime representation.
    /// </summary>
    public TypeSymbol CreateIntersectionTypeSymbol(params TypeSymbol[] constituentTypes)
        => IntersectionTypeSymbolImplementation.Create(constituentTypes);

    /// <summary>Creates an experimental structural union without selecting a carrier representation.</summary>
    public TypeSymbol CreateStructuralUnionTypeSymbol(params TypeSymbol[] constituentTypes)
        => StructuralUnionTypeSymbolImplementation.Create(constituentTypes);

    public TypeSymbol CreatePointerTypeSymbol(TypeSymbol pointedAtType)
    {
        return new PointerTypeSymbolImplementation(pointedAtType);
    }
    public TypeSymbol CreateFunctionTypeSymbol(TypeSymbol[] parameterTypes, TypeSymbol returnType)
        => CreateFunctionTypeSymbol(parameterTypes, returnType, applyRuntimeResultPolicy: true);

    // Metadata no-result signatures must retain their ABI even when source unit
    // callbacks use an inhabited result under the selected runtime contract.
    internal TypeSymbol CreateNoResultFunctionTypeSymbol(TypeSymbol[] parameterTypes)
        => CreateFunctionTypeSymbol(parameterTypes, GetSpecialType(SpecialType.System_Void), applyRuntimeResultPolicy: false);

    private TypeSymbol CreateFunctionTypeSymbol(TypeSymbol[] parameterTypes, TypeSymbol returnType, bool applyRuntimeResultPolicy)
    {
        var systemNamespace = SymbolLookup.GetNamespace("System");

        var allTypes = parameterTypes.ToList();
        bool isAction = returnType.SpecialType == SpecialType.System_Void || returnType.SpecialType == SpecialType.System_Unit;
        // The neoCLR nominal delegate ABI uses an inhabited unit result too.
        // This transport rule does not introduce structural function semantics.
        if (isAction && applyRuntimeResultPolicy && _target.RuntimeContract.UsesInhabitedDelegateResults)
        {
            returnType = GetSpecialType(SpecialType.System_Unit);
            isAction = false;
        }

        if (_target.RuntimeContract.UsesStructuralFunctions)
            return new StructuralFunctionTypeSymbol(parameterTypes.ToImmutableArray(),
                ImmutableArray.CreateRange(Enumerable.Repeat(RefKind.None, parameterTypes.Length)), returnType,
                (NamedTypeSymbol)GetSpecialType(SpecialType.System_Object), this);

        if (!isAction)
            allTypes.Add(returnType);

        string delegateName = isAction ? "Action" : "Func";
        NamedTypeSymbol? delegateType = systemNamespace?.GetMembers(delegateName)
            .OfType<NamedTypeSymbol>()
            .FirstOrDefault(t => t.Arity == allTypes.Count);

        if (delegateType is null)
        {
            var metadataName = $"System.{delegateName}`{allTypes.Count}";
            delegateType = GetTypeByMetadataName(metadataName);
        }

        if (delegateType is not null)
            return delegateType.Construct(allTypes.ToArray());

        var parameterImmutable = parameterTypes.ToImmutableArray();
        var refKinds = ImmutableArray.CreateRange(Enumerable.Repeat(RefKind.None, parameterTypes.Length));
        return GetOrAddSynthesizedDelegate(parameterImmutable, refKinds, returnType);
    }

    internal bool UsesInhabitedDelegateResults => _target.RuntimeContract.UsesInhabitedDelegateResults;

    internal bool UsesStructuralFunctions => _target.RuntimeContract.UsesStructuralFunctions;

    internal bool UsesStructuralTuples => _target.RuntimeContract.UsesStructuralTuples;

    internal bool UsesStructuralCompositions => _target.RuntimeContract.UsesStructuralCompositions;

    internal string RuntimeUnionInterfaceTypeName => _target.RuntimeContract.UnionInterfaceTypeName;

    internal string RuntimeAsyncStateMachineTypeName => _target.RuntimeContract.AsyncStateMachineTypeName;

    internal string RuntimeRecordCloneMethodName => _target.RuntimeContract.RecordCloneMethodName;

    internal string RuntimeRecordEquatableTypeName => _target.RuntimeContract.RecordEquatableTypeName;

    internal string RuntimeTupleTypeName => _target.RuntimeContract.TupleTypeName;

    public TypeSymbol CreateTupleTypeSymbol(IEnumerable<(string? name, TypeSymbol type)> elements)
    {
        var elementArray = elements.ToArray();
        var arity = elementArray.Length;
        if (arity == 0)
            return GetSpecialType(SpecialType.System_Unit);

        if (UsesStructuralTuples)
            return new StructuralTupleTypeSymbol(elementArray);

        NamedTypeSymbol? ResolveDefinition(int count)
        {
            var metadataName = $"{RuntimeTupleTypeName}`{count}";
            return SymbolLookup.GetTypeByMetadataNameMetadataOnly(metadataName) ?? GetTypeByMetadataName(metadataName);
        }

        var storage = TupleStorageLayout.Construct(elementArray.Select(e => e.type).ToArray(), ResolveDefinition);
        if (storage is null) return ErrorTypeSymbol;
        return (TypeSymbol?)TupleStorageLayout.Project(storage, TupleStorageLayout.Describe(storage), elementArray) ?? ErrorTypeSymbol;
    }

    public TypeSymbol ConstructGenericType(NamedTypeSymbol genericDefinition, TypeSymbol[] typeArgs)
    {
        return genericDefinition.Construct(typeArgs);
    }

    private TypeSymbol ResolveTypeSyntax(TypeSyntax typeSyntax, Symbol container)
    {
        switch (typeSyntax)
        {
            case ByRefTypeSyntax refType:
                {
                    var elementType = ResolveTypeSyntax(refType.ElementType, container);
                    return new RefTypeSymbol(elementType);
                }

            case PredefinedTypeSyntax predefined:
                return ResolvePredefinedType(predefined);

            case IdentifierNameSyntax id:
                if (container is NamedTypeSymbol namedType)
                {
                    var typeParameter = namedType.TypeParameters.FirstOrDefault(tp => tp.Name == id.Identifier.ValueText);
                    if (typeParameter is not null)
                        return typeParameter;
                }

                return (container switch
                {
                    NamespaceSymbol ns => ns.LookupType(id.Identifier.ValueText),
                    NamedTypeSymbol nt => nt.ContainingNamespace.LookupType(id.Identifier.ValueText),
                    _ => null
                }) as TypeSymbol ?? ErrorTypeSymbol;

            case QualifiedNameSyntax qn:
                {
                    // Resolve left as namespace, then right as type
                    var leftName = qn.Left.ToString();
                    string rightName = string.Empty;
                    if (qn.Right is IdentifierNameSyntax ifname)
                    {
                        rightName = ifname.Identifier.ValueText;
                    }

                    var ns = (container switch
                    {
                        NamespaceSymbol nns => nns,
                        NamedTypeSymbol nt => nt.ContainingNamespace,
                        _ => null
                    });

                    var resolvedNs = ns?.LookupNamespace(leftName);
                    if (resolvedNs is not null)
                        return resolvedNs.LookupType(rightName) as TypeSymbol ?? ErrorTypeSymbol;

                    // Fallback: treat as metadata name
                    var metadata = qn.ToString();
                    return GetTypeByMetadataName(metadata) ?? ErrorTypeSymbol;
                }

            case GenericNameSyntax gn:
                {
                    var def = (container switch
                    {
                        NamespaceSymbol ns => ns.LookupType(gn.Identifier.ValueText),
                        NamedTypeSymbol nt => nt.ContainingNamespace.LookupType(gn.Identifier.ValueText),
                        _ => null
                    }) as NamedTypeSymbol;

                    if (def is null)
                        return ErrorTypeSymbol;

                    var args = gn.TypeArgumentList.Arguments
                        .Select(a => ResolveTypeSyntax(a.Type, container))
                        .ToArray();

                    return def.Construct(args);
                }

            default:
                return ErrorTypeSymbol;
        }
    }

    public TypeSymbol ResolvePredefinedType(PredefinedTypeSyntax predefinedType)
    {
        var keywordKind = predefinedType.Keyword.Kind;
        if (keywordKind == SyntaxKind.CharKeyword && !SupportsCharKeyword)
            return ErrorTypeSymbol;

        var specialType = keywordKind switch
        {
            SyntaxKind.BoolKeyword => SpecialType.System_Boolean,
            SyntaxKind.CharKeyword => SpecialType.System_Char,
            SyntaxKind.SByteKeyword => SpecialType.System_SByte,
            SyntaxKind.ShortKeyword => SpecialType.System_Int16,
            SyntaxKind.UShortKeyword => SpecialType.System_UInt16,
            SyntaxKind.DoubleKeyword => SpecialType.System_Double,
            SyntaxKind.DecimalKeyword => SpecialType.System_Decimal,
            SyntaxKind.FloatKeyword => SpecialType.System_Single,
            SyntaxKind.IntKeyword => SpecialType.System_Int32,
            SyntaxKind.UIntKeyword => SpecialType.System_UInt32,
            SyntaxKind.LongKeyword => SpecialType.System_Int64,
            SyntaxKind.ULongKeyword => SpecialType.System_UInt64,
            SyntaxKind.NIntKeyword => SpecialType.System_IntPtr,
            SyntaxKind.NUIntKeyword => SpecialType.System_UIntPtr,
            SyntaxKind.ByteKeyword => SpecialType.System_Byte,
            SyntaxKind.ObjectKeyword => SpecialType.System_Object,
            SyntaxKind.StringKeyword => SpecialType.System_String,
            SyntaxKind.UnitKeyword => SpecialType.System_Unit,
            _ => throw new Exception($"Unexpected predefined keyword: {keywordKind}")
        };

        return GetSpecialType(specialType)
               ?? throw new Exception($"Special type not found for: {specialType}");
    }

    public TypeSymbol? GetType(Type type)
    {
        return ReflectionTypeLoader.ResolveType(type);
    }

    public Symbol? GetAssemblyOrModuleSymbol(MetadataReference metadataReference)
    {
        if (!_metadataReferenceSymbols.TryGetValue(metadataReference, out var symbol))
        {
            if (metadataReference is CompilationReference compilationReference)
            {
                var compilation = compilationReference.Compilation;
                compilation.EnsureSetup();
                compilation.EnsureSourceTypesInitialized();
                symbol = compilation.Assembly;
            }
            else
            {
                symbol = _semanticDataLoader.LoadReference(metadataReference);
                if (symbol is null)
                    return null;
            }

            _metadataReferenceSymbols[metadataReference] = (AssemblySymbol)symbol!;
        }
        return symbol;
    }

    // Transitional access for .NET implementation code. Keep setup ordering here;
    // host reflection lookup is not part of the shared semantic service contract.
    internal DotNetHostRuntime DotNetHostRuntime
    {
        get
        {
            EnsureSetup();
            return _target.HostRuntime;
        }
    }

    internal NamespaceSymbol? GetNamespaceSymbolCached(string? ns)
    {
        EnsureSetup();

        if (ns is null)
            return GlobalNamespace;

        var cacheKey = ns;
        if (_namespaceSymbolCache.TryGetValue(cacheKey, out var cached))
            return ReferenceEquals(cached, s_missingMetadataType) ? null : (NamespaceSymbol)cached;

        var resolved = GetNamespaceSymbolUncached(ns);
        if (resolved is null && !_sourceDeclarationsDeclared)
            return null;

        _namespaceSymbolCache.TryAdd(cacheKey, resolved ?? s_missingMetadataType);
        return resolved;
    }

    private void InvalidateNamespaceSymbolLookupCache()
    {
        _namespaceSymbolCache.Clear();
    }

    private NamespaceSymbol? GetNamespaceSymbolUncached(string? ns)
    {
        if (ns is null)
            return GlobalNamespace;

        var namespaceParts = ns.Split('.', StringSplitOptions.RemoveEmptyEntries);
        if (namespaceParts.Length == 0)
            return GlobalNamespace;

        var fromSource = TryResolve(GlobalNamespace, namespaceParts);
        if (fromSource is not null)
            return fromSource;

        foreach (var referencedAssembly in ReferencedAssemblySymbols)
        {
            var candidate = TryResolve(referencedAssembly.GlobalNamespace, namespaceParts);
            if (candidate is not null)
                return candidate;
        }

        return null;

        static NamespaceSymbol? TryResolve(NamespaceSymbol root, string[] parts)
        {
            var current = root;
            foreach (var part in parts)
            {
                current = current.LookupNamespace(part)
                    ?? current.GetMembers(part)
                        .OfType<NamespaceSymbol>()
                        .FirstOrDefault();

                if (current is null)
                    return null;
            }

            return current;
        }
    }

    public NamedTypeSymbol? GetTypeByMetadataName(string metadataName)
    {
        EnsureSetup();
        if (Options.TargetPlatform == TargetPlatform.NeoCLR && Options.MetadataImportOptions?.UseSourceCore == true)
        {
            EnsureSourceTypeDeclarationsDeclared();
            if (Assembly.GetTypeByMetadataName(metadataName) is { } sourceCoreType)
                return sourceCoreType;
        }
        if ((UsesSourceObjectRoot || Options.MetadataImportOptions?.ObjectAssemblyName is not null) && metadataName == "System.Object")
            return GetSpecialType(SpecialType.System_Object) is { TypeKind: not TypeKind.Error } root ? root : null;
        if (Options.MetadataImportOptions is { PrimitiveAssemblies.Count: > 0 } imports)
            foreach (var special in imports.PrimitiveAssemblies.Keys)
                if (_target.RuntimeContract.GetSpecialTypeMetadataName(special) == metadataName)
                    return GetSpecialType(special) is { TypeKind: not TypeKind.Error } selected ? selected : null;

        if (_metadataTypeCache.TryGetValue(metadataName, out var cached))
            return ReferenceEquals(cached, s_missingMetadataType) ? null : (NamedTypeSymbol)cached;

        if (!_isDeclaringSourceTypes)
        {
            EnsureSourceTypesInitialized();

            if (Assembly.GetTypeByMetadataName(metadataName) is { } sourceType)
            {
                _metadataTypeCache.TryAdd(metadataName, sourceType);
                return sourceType;
            }
        }

        if (_macroSyntaxTrees.Length > 0)
        {
            EnsureMacroSignatureCompilation();
            if (_macroSignatureCompilation?.GetTypeByMetadataName(metadataName) is { } macroType)
            {
                if (!_isDeclaringSourceTypes)
                    _metadataTypeCache.TryAdd(metadataName, macroType);
                return macroType;
            }
        }

        var metadataType = TryGetMetadataReferenceTypeByMetadataName(metadataName);
        if (metadataType is not null)
        {
            // Metadata selected while source declarations are incomplete is provisional.
            if (!_isDeclaringSourceTypes)
                _metadataTypeCache.TryAdd(metadataName, metadataType);
            return metadataType;
        }

        // Reentrant declaration lookup excludes source types; absence is provisional.
        if (!_isDeclaringSourceTypes)
            _metadataTypeCache.TryAdd(metadataName, s_missingMetadataType);
        return null;
    }

    internal NamedTypeSymbol? GetTypeByMetadataName(NamespaceSymbol currentNamespace, string metadataName)
    {
        EnsureSetup();

        var namespaceName = currentNamespace.ToMetadataName() ?? string.Empty;
        var cacheKey = namespaceName + "\0" + metadataName;
        if (_scopedMetadataTypeCache.TryGetValue(cacheKey, out var cached))
            return ReferenceEquals(cached, s_missingMetadataType) ? null : (NamedTypeSymbol)cached;

        var qualifiedMetadataName = currentNamespace.QualifyName(metadataName);
        var resolved = GetTypeByMetadataName(qualifiedMetadataName) ?? GetTypeByMetadataName(metadataName);
        if (!_isDeclaringSourceTypes)
            _scopedMetadataTypeCache.TryAdd(cacheKey, resolved ?? s_missingMetadataType);
        return resolved;
    }

    internal NamedTypeSymbol? TryGetMetadataReferenceTypeByMetadataName(NamespaceSymbol currentNamespace, string metadataName)
    {
        EnsureSetup();

        var namespaceName = currentNamespace.ToMetadataName() ?? string.Empty;
        var qualifiedMetadataName = currentNamespace.QualifyName(metadataName);
        return TryGetMetadataReferenceTypeByMetadataName(qualifiedMetadataName)
            ?? TryGetMetadataReferenceTypeByMetadataName(metadataName);
    }

    internal NamedTypeSymbol? TryGetMetadataReferenceTypeByMetadataName(string metadataName)
    {
        EnsureSetup();

        if (_metadataReferenceTypeCache.TryGetValue(metadataName, out var cached))
            return ReferenceEquals(cached, s_missingMetadataType) ? null : (NamedTypeSymbol)cached;

        var resolved = GetMetadataReferenceTypeByMetadataNameUncached(metadataName);
        _metadataReferenceTypeCache.TryAdd(metadataName, resolved ?? s_missingMetadataType);
        return resolved;
    }

    private NamedTypeSymbol? GetMetadataReferenceTypeByMetadataNameUncached(string metadataName)
    {
        NamedTypeSymbol? bestMatch = null;

        foreach (var assembly in GetMetadataReferenceSymbolsForLookup(metadataName))
        {
            var type = assembly.GetTypeByMetadataName(metadataName);
            if (type is null)
                continue;

            if (bestMatch is null)
            {
                bestMatch = type;
                if (IsStrongMetadataAssemblyMatch(metadataName, assembly.Name))
                    break;

                continue;
            }
        }

        return bestMatch;
    }

    private IEnumerable<AssemblySymbol> GetMetadataReferenceSymbolsForLookup(string metadataName)
        => _metadataReferenceSymbols.Values
            .OrderByDescending(assembly => GetMetadataAssemblyAffinity(metadataName, assembly.Name))
            .ThenBy(assembly => assembly.Name, StringComparer.Ordinal);

    private static int GetMetadataAssemblyAffinity(string metadataName, string? assemblyName)
    {
        if (string.IsNullOrWhiteSpace(assemblyName))
            return 0;

        if (IsStrongMetadataAssemblyMatch(metadataName, assemblyName))
            return 1_000 + assemblyName.Length;

        var metadataParts = metadataName.Split('.');
        var assemblyParts = assemblyName.Split('.');
        var score = 0;
        for (var i = 0; i < metadataParts.Length && i < assemblyParts.Length; i++)
        {
            if (!string.Equals(metadataParts[i], assemblyParts[i], StringComparison.Ordinal))
                break;

            score += 10;
        }

        return score;
    }

    private static bool IsStrongMetadataAssemblyMatch(string metadataName, string? assemblyName)
        => !string.IsNullOrWhiteSpace(assemblyName) &&
           metadataName.Length > assemblyName.Length &&
           metadataName.StartsWith(assemblyName, StringComparison.Ordinal) &&
           metadataName[assemblyName.Length] == '.';

    private void EnsureSourceTypesInitialized()
    {
        EnsureSourceDeclarationsDeclared();
    }

    internal NamedTypeSymbol? GetTypeByMetadataName(string metadataName, string preferredAssembly)
    {
        EnsureSetup();
        if (Options.TargetPlatform == TargetPlatform.NeoCLR && Options.MetadataImportOptions?.UseSourceCore == true && preferredAssembly == AssemblyName)
        {
            EnsureSourceTypeDeclarationsDeclared();
            return Assembly.GetTypeByMetadataName(metadataName);
        }

        var cacheKey = preferredAssembly + "\0" + metadataName;
        if (_preferredMetadataTypeCache.TryGetValue(cacheKey, out var cached))
            return ReferenceEquals(cached, s_missingMetadataType) ? null : (NamedTypeSymbol)cached;

        NamedTypeSymbol? resolved = null;

        foreach (var assembly in _metadataReferenceSymbols.Values)
        {
            if (!string.Equals(assembly.Name, preferredAssembly, StringComparison.OrdinalIgnoreCase))
                continue;

            var type = assembly.GetTypeByMetadataName(metadataName);
            if (type is not null)
            {
                resolved = type;
                break;
            }
        }

        _preferredMetadataTypeCache.TryAdd(cacheKey, resolved ?? s_missingMetadataType);
        return resolved;
    }

    public NamedTypeSymbol GetSpecialType(SpecialType specialType)
    {
        if (Options.TargetPlatform == TargetPlatform.NeoCLR && Options.MetadataImportOptions?.UseSourceCore == true &&
            specialType != SpecialType.System_Unit)
        {
            EnsureSetup();
            if (setup) EnsureSourceTypeDeclarationsDeclared();
            return Assembly.GetTypeByMetadataName(_target.RuntimeContract.GetSpecialTypeMetadataName(specialType))
                ?? (NamedTypeSymbol)ErrorTypeSymbol;
        }
        if (specialType == SpecialType.System_Object && UsesSourceObjectRoot)
        {
            EnsureSetup();
            if (setup)
                EnsureSourceTypeDeclarationsDeclared();
            if (_sourceTypeDeclarationsDeclared)
                return _sourceObjectRoot ?? (NamedTypeSymbol)ErrorTypeSymbol;
        }
        if (specialType is SpecialType.System_Unit)
            return UnitTypeSymbol;

        return _specialTypeCache.GetOrAdd(specialType, ResolveSpecialType);
    }

    internal NamedTypeSymbol GetPrimitiveMemberProvider(SpecialType specialType)
    {
        var storage = GetSpecialType(specialType);
        if (Options.TargetPlatform == TargetPlatform.NeoCLR &&
            Options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(specialType) == true)
        {
            EnsureSourceTypeDeclarationsDeclared();
            return Assembly.GetTypeByMetadataName(storage.ToFullyQualifiedMetadataName()) ?? (NamedTypeSymbol)ErrorTypeSymbol;
        }
        return storage;
    }

    private NamedTypeSymbol ResolveSpecialType(SpecialType specialType)
    {
        var metadataName = _target.RuntimeContract.GetSpecialTypeMetadataName(specialType);
        if (specialType == SpecialType.System_Object && Options.MetadataImportOptions?.ObjectAssemblyName is { } objectProvider)
        {
            var selected = GetTypeByMetadataName(metadataName, objectProvider);
            return Options.TargetPlatform == TargetPlatform.NeoCLR && selected?.ContainingAssembly is Raven.CodeAnalysis.Metadata.ImportedAssemblySymbol { ResolvedArtifact: not null } &&
                selected.SpecialType == SpecialType.System_Object ? selected : (NamedTypeSymbol)ErrorTypeSymbol;
        }
        if (Options.MetadataImportOptions?.PrimitiveAssemblies.TryGetValue(specialType, out var provider) == true)
        {
            var selected = GetTypeByMetadataName(metadataName, provider);
            return selected?.SpecialType == specialType ? selected : (NamedTypeSymbol)ErrorTypeSymbol;
        }
        if (Options.MetadataImportOptions?.AsyncAssemblyName is { } asyncProvider &&
            specialType is SpecialType.System_Threading_Tasks_Task_T or SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T or SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine)
        {
            NamedTypeSymbol? selected;
            if (Options.TargetPlatform == TargetPlatform.NeoCLR && AssemblyName == asyncProvider)
            {
                EnsureSourceTypeDeclarationsDeclared();
                selected = Assembly.GetTypeByMetadataName(metadataName);
            }
            else
            {
                selected = GetTypeByMetadataName(metadataName, asyncProvider);
            }
            return selected?.SpecialType == specialType ? selected : (NamedTypeSymbol)ErrorTypeSymbol;
        }
        var preferredAssembly = _target.RuntimeContract.PreferredSpecialTypeAssemblyName;

        var type = TryGetMetadataReferenceTypeByMetadataName(metadataName);

        if (type is NamedTypeSymbol { ContainingAssembly: { Name: var assemblyName } } &&
            !string.Equals(assemblyName, preferredAssembly, StringComparison.OrdinalIgnoreCase))
        {
            var preferred = GetTypeByMetadataName(metadataName, preferredAssembly);
            if (preferred is not null)
                type = preferred;
        }

        return type ?? (NamedTypeSymbol)ErrorTypeSymbol;
    }

    private static void InitializeTypeParameters(
      SourceNamedTypeSymbol typeSymbol,
      TypeParameterListSyntax? typeParameterList,
      SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
      SyntaxTree syntaxTree,
      DiagnosticBag? diagnostics = null) // optional: for unknown/dup clause reporting
    {
        if (typeParameterList is null || typeParameterList.Parameters.Count == 0)
            return;

        // Index clauses by parameter name (where T: ...)
        Dictionary<string, List<TypeParameterConstraintClauseSyntax>>? clausesByName = null;
        if (constraintClauses.Count > 0)
        {
            clausesByName = new Dictionary<string, List<TypeParameterConstraintClauseSyntax>>(StringComparer.Ordinal);

            foreach (var clause in constraintClauses)
            {
                var name = clause.TypeParameter.Identifier.ValueText;

                if (!clausesByName.TryGetValue(name, out var list))
                    clausesByName[name] = list = new List<TypeParameterConstraintClauseSyntax>();

                list.Add(clause);
            }
        }

        // Optional: validate clause names and duplicates
        if (diagnostics is not null && clausesByName is not null)
        {
            var declared = new HashSet<string>(
                typeParameterList.Parameters.Select(p => p.Identifier.ValueText),
                StringComparer.Ordinal);

            foreach (var (name, list) in clausesByName)
            {
                if (!declared.Contains(name))
                {
                    // You’ll want a real diagnostic here.
                    // diagnostics.Report... (unknown type parameter in constraint clause)
                }

                // If you want to forbid multiple where-clauses per parameter:
                // if (list.Count > 1) diagnostics.Report... (duplicate constraint clause)
            }
        }

        var builder = ImmutableArray.CreateBuilder<TypeParameterSymbol>(typeParameterList.Parameters.Count);
        int ordinal = 0;

        foreach (var parameter in typeParameterList.Parameters)
        {
            var identifier = parameter.Identifier;
            var location = syntaxTree.GetLocation(identifier.Span);
            var reference = parameter.GetReference();

            // 1) inline constraints on the parameter node
            var (inlineKind, inlineRefs) = TypeParameterConstraintAnalyzer.AnalyzeInline(parameter);

            // 2) where-clauses targeting this parameter name
            var clauseKind = TypeParameterConstraintKind.None;
            var clauseRefsBuilder = ImmutableArray.CreateBuilder<SyntaxReference>();

            if (clausesByName is not null &&
                clausesByName.TryGetValue(parameter.Identifier.ValueText, out var matchingClauses))
            {
                foreach (var clause in matchingClauses)
                {
                    var (k, refs) = TypeParameterConstraintAnalyzer.AnalyzeClause(clause);
                    clauseKind |= k;
                    clauseRefsBuilder.AddRange(refs);
                }
            }

            var mergedKind = inlineKind | clauseKind;
            var mergedRefs = inlineRefs.AddRange(clauseRefsBuilder.ToImmutable());

            var variance = GetDeclaredVariance(parameter);

            var typeParameter = new SourceTypeParameterSymbol(
                identifier.Text,
                typeSymbol,
                typeSymbol,
                typeSymbol.ContainingNamespace,
                [location],
                [reference],
                ordinal++,
                mergedKind,
                mergedRefs,
                variance);

            builder.Add(typeParameter);
        }

        typeSymbol.SetTypeParameters(builder.MoveToImmutable());
    }

    private static VarianceKind GetDeclaredVariance(TypeParameterSyntax parameter)
    {
        return parameter.VarianceKeyword.Kind switch
        {
            SyntaxKind.OutKeyword => VarianceKind.Out,
            SyntaxKind.InKeyword => VarianceKind.In,
            _ => VarianceKind.None,
        };
    }

    internal TypeSymbol? TryBindTypeSyntaxWithoutBinder(TypeSyntax syntax)
    {
        // Minimal binding for explicit generic type arguments at overload-resolution time.
        // Supports predefined types and simple/qualified identifiers via metadata lookup.
        // Full fidelity binding still happens in the binder.

        switch (syntax)
        {
            case PredefinedTypeSyntax pts:
                return ResolvePredefinedType(pts);

            case IdentifierNameSyntax id:
                return GetTypeByMetadataName(id.Identifier.ValueText) ?? ErrorTypeSymbol;

            case QualifiedNameSyntax q:
                {
                    // Use the display string as a metadata name best-effort.
                    var name = q.ToString();
                    return GetTypeByMetadataName(name) ?? ErrorTypeSymbol;
                }

            case GenericNameSyntax:
                // Nested generic type args in explicit method arg lists are not supported here yet.
                return ErrorTypeSymbol;

            default:
                return ErrorTypeSymbol;
        }
    }
}
