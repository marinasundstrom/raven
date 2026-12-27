using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CompilationDiagnosticServices : DiagnosticSetupServices, AsyncReturnTypeServices, TypeInferenceServices
{
    Diagnostic? GetTargetDiagnostic();
    ImmutableArray<Diagnostic> RegistryDiagnostics { get; }
    ImmutableArray<Diagnostic> GetEntryPointDiagnostics(CancellationToken cancellationToken);
    bool HasEntryPoint(CancellationToken cancellationToken);
    IImmutableList<Diagnostic> GetModelDiagnostics(SyntaxTree tree, CancellationToken cancellationToken);
    IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(CompilationUnitSyntax root);
    BoundNode? GetAsyncBody(SyntaxTree tree, SyntaxNode body, AccessorDeclarationSyntax? accessor, out TypeSymbol? accessorReturnType);
}

public partial class Compilation : CompilationDiagnosticServices
{
    Diagnostic? CompilationDiagnosticServices.GetTargetDiagnostic() => GetTargetCoreConfigurationDiagnostic();
    ImmutableArray<Diagnostic> CompilationDiagnosticServices.RegistryDiagnostics => GetMacroRegistry().Diagnostics;
    ImmutableArray<Diagnostic> CompilationDiagnosticServices.GetEntryPointDiagnostics(CancellationToken cancellationToken) =>
        GetEntryPointDiagnostics(cancellationToken);
    bool CompilationDiagnosticServices.HasEntryPoint(CancellationToken cancellationToken) => GetEntryPoint(cancellationToken) is not null;
    IImmutableList<Diagnostic> CompilationDiagnosticServices.GetModelDiagnostics(SyntaxTree tree, CancellationToken cancellationToken) =>
        GetSemanticModel(tree).GetDiagnostics(cancellationToken);
    IReadOnlyList<GlobalStatementSyntax> CompilationDiagnosticServices.GetBindableGlobalStatements(CompilationUnitSyntax root) =>
        GetBindableGlobalStatements(root);

    BoundNode? CompilationDiagnosticServices.GetAsyncBody(SyntaxTree tree, SyntaxNode body,
        AccessorDeclarationSyntax? accessor, out TypeSymbol? accessorReturnType)
    {
        var model = GetSemanticModel(tree);
        var bound = model.GetBoundNode(body);
        accessorReturnType = bound is BoundBlockStatement && accessor is not null
            ? (model.GetDeclaredSymbol(accessor) as MethodSymbol)?.ReturnType
            : null;
        return bound;
    }

    public ImmutableArray<Diagnostic> GetDiagnostics(CompilationWithAnalyzersOptions? analyzerOptions = null, CancellationToken cancellationToken = default)
        => CollectCompilationDiagnostics(this, null, analyzerOptions, cancellationToken);

    public ImmutableArray<Diagnostic> GetDiagnostics(SyntaxTree syntaxTree, CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);
        return CollectCompilationDiagnostics(this, syntaxTree, analyzerOptions, cancellationToken);
    }

    internal ImmutableArray<Diagnostic> CollectCompilationDiagnostics(CompilationDiagnosticServices services, SyntaxTree? syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null, CancellationToken cancellationToken = default)
    {
        var isMacroTree = syntaxTree is not null && MacroSyntaxTrees.Contains(syntaxTree);
        if (syntaxTree is not null && !isMacroTree && !SyntaxTrees.Contains(syntaxTree))
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        cancellationToken.ThrowIfCancellationRequested();
        if (services.GetSetupDiagnostic() is { } failure)
            return [failure];

        var diagnostics = new List<Diagnostic>();
        var reportSuppressed = analyzerOptions?.ReportSuppressedDiagnostics ?? false;

        if (syntaxTree is null)
        {
            if (services.GetTargetDiagnostic() is { } targetDiagnostic)
                Add(targetDiagnostic);
            foreach (var diagnostic in CallableDeclarations.Diagnostics)
                Add(diagnostic);
            foreach (var diagnostic in GeneratorDiagnostics)
                Add(diagnostic);
        }

        if (syntaxTree is null || isMacroTree)
            AddMatching(services.MacroPartitionDiagnostics);

        if (!isMacroTree)
        {
            if (syntaxTree is null)
            {
                foreach (var tree in SyntaxTrees)
                    AddTree(tree);
                AddFileScopeDiagnostics();
            }
            else
            {
                AddTree(syntaxTree);
            }

            cancellationToken.ThrowIfCancellationRequested();
            AddMatching(services.RegistryDiagnostics);
            cancellationToken.ThrowIfCancellationRequested();
            var entryPoints = services.GetEntryPointDiagnostics(cancellationToken);
            AddMatching(entryPoints);
            diagnostics.RemoveAll(d => ShouldSuppressAsyncLacksAwait(services, d, syntaxTree, cancellationToken));

            if (syntaxTree is null)
            {
                if (!IsSubmission && Options.OutputKind == OutputKind.ConsoleApplication &&
                    entryPoints.IsDefaultOrEmpty && !services.HasEntryPoint(cancellationToken))
                    Add(Diagnostic.Create(CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint, Location.None));
                if (Options.AllowUnsafe)
                    Add(Diagnostic.Create(CompilerDiagnostics.UnsafeModeEnabled, Location.None));
            }
        }

        return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        void Add(Diagnostic diagnostic)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (ApplyCompilationOptions(diagnostic, reportSuppressed, cancellationToken) is { } mapped)
                diagnostics.Add(mapped);
        }

        void AddMatching(ImmutableArray<Diagnostic> candidates)
        {
            foreach (var candidate in candidates)
            {
                cancellationToken.ThrowIfCancellationRequested();
                if (syntaxTree is null || BelongsToTree(candidate, syntaxTree))
                    Add(candidate);
            }
        }

        void AddTree(SyntaxTree tree)
        {
            cancellationToken.ThrowIfCancellationRequested();
            foreach (var diagnostic in tree.GetDiagnostics(cancellationToken))
                Add(diagnostic);
            foreach (var diagnostic in services.GetModelDiagnostics(tree, cancellationToken))
                Add(diagnostic);
        }

        void AddFileScopeDiagnostics()
        {
            // Defer the first diagnostic until another file contains executable code.
            GlobalStatementSyntax? first = null;
            var reportedFirst = false;
            foreach (var tree in SyntaxTrees)
            {
                cancellationToken.ThrowIfCancellationRequested();
                var globals = services.GetBindableGlobalStatements(tree.GetRoot(cancellationToken));
                for (var i = 0; i < globals.Count; i++)
                {
                    var global = globals[i];
                    if (global.Statement is FunctionStatementSyntax)
                        continue;

                    if (first is null)
                        first = global;
                    else
                    {
                        if (!reportedFirst)
                        {
                            Add(Diagnostic.Create(CompilerDiagnostics.FileScopedCodeMultipleFiles, first.GetLocation()));
                            reportedFirst = true;
                        }
                        Add(Diagnostic.Create(CompilerDiagnostics.FileScopedCodeMultipleFiles, global.GetLocation()));
                    }
                    break;
                }
            }
        }
    }

    private static bool ShouldSuppressAsyncLacksAwait(CompilationDiagnosticServices services, Diagnostic diagnostic,
        SyntaxTree? requestedTree, CancellationToken cancellationToken)
    {
        if (diagnostic.Id != CompilerDiagnostics.AsyncLacksAwait.Id ||
            diagnostic.Location.SourceTree is not { } tree ||
            (requestedTree is not null && !ReferenceEquals(tree, requestedTree)))
            return false;

        var node = tree.GetRoot(cancellationToken).FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);
        var declaration = node.AncestorsAndSelf().FirstOrDefault(static n =>
            n is FunctionStatementSyntax or MethodDeclarationSyntax or AccessorDeclarationSyntax);
        SyntaxNode? body = declaration switch
        {
            FunctionStatementSyntax function => (SyntaxNode?)function.Body ?? function.ExpressionBody?.Expression,
            MethodDeclarationSyntax method => (SyntaxNode?)method.Body ?? method.ExpressionBody?.Expression,
            AccessorDeclarationSyntax accessor => (SyntaxNode?)accessor.Body ?? accessor.ExpressionBody?.Expression,
            _ => null
        };
        if (body is null)
            return false;
        if (ContainsAwaitExpressionOutsideNestedFunctions(body))
            return true;

        var bound = services.GetAsyncBody(tree, body, declaration as AccessorDeclarationSyntax, out var returnType);
        if (bound is BoundBlockStatement block && returnType is { TypeKind: not TypeKind.Error } &&
            AsyncReturnTypeUtilities.ExtractAsyncResultType(services, returnType) is { SpecialType: SpecialType.System_Unit or SpecialType.System_Void })
        {
            foreach (var statement in block.Statements)
            {
                if (statement is BoundReturnStatement { Expression.Type: { TypeKind: not TypeKind.Error } expressionType } &&
                    services.ClassifyConversion(expressionType, returnType, includeUserDefined: true).Exists)
                    return true;
            }
        }

        return bound is not null && BoundAwaitAnalysis.ContainsAwait(bound);
    }

    public ImmutableArray<Diagnostic> GetSyntaxDiagnostics(
        SyntaxTree syntaxTree,
        CompilationWithAnalyzersOptions? analyzerOptions = null,
        CancellationToken cancellationToken = default)
    {
        ArgumentNullException.ThrowIfNull(syntaxTree);

        if (!SyntaxTrees.Contains(syntaxTree))
            throw new ArgumentException("Syntax tree is not part of compilation", nameof(syntaxTree));

        cancellationToken.ThrowIfCancellationRequested();

        List<Diagnostic>? diagnostics = null;
        var reportSuppressed = analyzerOptions?.ReportSuppressedDiagnostics ?? false;
        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (ApplyCompilationOptions(diagnostic, reportSuppressed, cancellationToken) is { } mapped)
                (diagnostics ??= []).Add(mapped);
        }

        return diagnostics is null
            ? []
            : diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();
    }

    internal Diagnostic? ApplyCompilationOptions(
        Diagnostic diagnostic,
        bool reportSuppressedDiagnostics = false,
        CancellationToken cancellationToken = default)
    {
        if (!Options.EnableSuggestions &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.OriginalCodeKey) &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.RewrittenCodeKey))
        {
            return null;
        }

        var options = Options.SpecificDiagnosticOptions;
        if (!options.TryGetValue(diagnostic.Id, out var report))
            options.TryGetValue("*", out report);

        if (report == ReportDiagnostic.Suppress ||
            (report == ReportDiagnostic.Default && !diagnostic.Descriptor.IsEnabledByDefault))
            return reportSuppressedDiagnostics ? diagnostic.WithSuppression(true) : null;

        var severity = report switch
        {
            ReportDiagnostic.Error => DiagnosticSeverity.Error,
            ReportDiagnostic.Warn => DiagnosticSeverity.Warning,
            ReportDiagnostic.Info => DiagnosticSeverity.Info,
            ReportDiagnostic.Hidden => DiagnosticSeverity.Hidden,
            _ => diagnostic.Severity
        };
        var mapped = severity == diagnostic.Severity ? diagnostic : diagnostic.WithSeverity(severity);

        // Source pragmas cannot suppress errors. Avoid scanning trivia for them.
        if (severity != DiagnosticSeverity.Error && mapped.Location.SourceTree is { } sourceTree)
        {
            var map = _sourceDiagnosticSuppressionMaps.GetOrAdd(sourceTree, static tree => SourceDiagnosticSuppressionMap.Create(tree));
            if (map.IsSuppressed(mapped))
                return reportSuppressedDiagnostics ? mapped.WithSuppression(true) : null;
        }

        return mapped;
    }
}
