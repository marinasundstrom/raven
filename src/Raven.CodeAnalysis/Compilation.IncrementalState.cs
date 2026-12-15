using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal readonly record struct VisibleValueScopeKey(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct VisibleValueDeclarationNodeDescriptor(TextSpan Span, SyntaxKind Kind);
    internal readonly record struct VisibleValueDeclarationDescriptor(string Name, int Start, VisibleValueDeclarationNodeDescriptor Declaration);
    internal readonly record struct VisibleValueDeclaration(string Name, int Start, SyntaxNode DeclarationNode);
    internal readonly record struct NodeInterestSymbolKey(TextSpan Span, SyntaxKind Kind);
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

    private readonly DescriptorState _descriptorState = new();
    private IncrementalCompilationState? _incrementalState;

    internal sealed class DescriptorState
    {
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<VisibleValueScopeKey, ImmutableArray<VisibleValueDeclarationDescriptor>>> VisibleValueScopeDeclarations { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, ImmutableArray<VisibleValueDeclarationDescriptor>>> VisibleValueScopeDeclarationsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<NodeInterestSymbolKey, NodeInterestSymbolDescriptor>> NodeInterestSymbolDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, NodeInterestSymbolDescriptor>> NodeInterestSymbolDescriptorsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<ContextualBindingRootKey, ContextualBindingRootDescriptor>> ContextualBindingRootDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, ContextualBindingRootDescriptor>> ContextualBindingRootDescriptorsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<InterestBindingRootKey, InterestBindingRootDescriptor>> InterestBindingRootDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, InterestBindingRootDescriptor>> InterestBindingRootDescriptorsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<ExecutableOwnerKey, ExecutableOwnerDescriptor>> ExecutableOwnerDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<FunctionExpressionRebindRootKey, FunctionExpressionRebindRootDescriptor>> FunctionExpressionRebindRootDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, FunctionExpressionRebindRootDescriptor>> FunctionExpressionRebindRootDescriptorsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<BinderParentAnchorKey, BinderParentAnchorDescriptor>> BinderParentAnchorDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, BinderParentAnchorDescriptor>> BinderParentAnchorDescriptorsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<ExecutableOwnerDescriptor, ImmutableArray<SemanticDiagnosticDescriptor>>> SemanticDiagnosticsByOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, ImmutableArray<SemanticDiagnosticDescriptor>>> SemanticDiagnosticsByRelativeOwner { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ImmutableHashSet<ExecutableOwnerDescriptor>> ChangedExecutableOwnerDescriptors { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<ExecutableOwnerDescriptor, MatchedExecutableOwner>> MatchedExecutableOwners { get; } = new();
        public ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<ExecutableOwnerDescriptor, OwnerRelativeTextChange>> ExecutableOwnerChanges { get; } = new();
        public ConcurrentDictionary<SyntaxTree, byte> SemanticDiagnosticTransferBlockedSyntaxTrees { get; } = new();
    }

    internal readonly record struct IncrementalMatchedSyntaxTree(
        SyntaxTree CurrentTree,
        SyntaxTree PreviousTree,
        ImmutableArray<MatchedExecutableOwner> Matches,
        ImmutableDictionary<ExecutableOwnerDescriptor, OwnerRelativeTextChange> OwnerChanges,
        bool BlocksSemanticDiagnosticTransfer);

    internal readonly record struct IncrementalChangedSyntaxTree(
        SyntaxTree CurrentTree,
        SyntaxTree PreviousTree,
        ImmutableArray<ExecutableOwnerDescriptor> ChangedOwners,
        ImmutableArray<MatchedExecutableOwner> MatchedOwners,
        ImmutableDictionary<ExecutableOwnerDescriptor, OwnerRelativeTextChange> OwnerChanges,
        bool BlocksSemanticDiagnosticTransfer,
        bool RequiresFullSemanticRebind)
    {
        public IncrementalMatchedSyntaxTree ToMatchedSyntaxTree()
            => new(CurrentTree, PreviousTree, MatchedOwners, OwnerChanges, BlocksSemanticDiagnosticTransfer);
    }

    internal readonly record struct IncrementalCompilationPlan(
        ImmutableArray<SyntaxTree> ReusedSyntaxTrees,
        ImmutableArray<IncrementalChangedSyntaxTree> ChangedSyntaxTrees,
        bool BlocksSemanticDiagnosticTransfer = false)
    {
        public ImmutableArray<IncrementalMatchedSyntaxTree> MatchedSyntaxTrees
            => ChangedSyntaxTrees
                .Where(static tree => !tree.MatchedOwners.IsDefaultOrEmpty)
                .Select(static tree => tree.ToMatchedSyntaxTree())
                .ToImmutableArray();

        public bool RequiresFullSemanticRebind
            => ChangedSyntaxTrees.Any(static tree => tree.RequiresFullSemanticRebind);
    }

    internal enum OwnerRelativeChangeKind
    {
        Unknown,
        BodyExpression,
        BodyDeclaration,
        SignatureOrDeclaration
    }

    internal readonly record struct OwnerRelativeTextChange(
        Text.TextSpan PreviousSpan,
        Text.TextSpan CurrentSpan,
        OwnerRelativeChangeKind Kind);

    internal sealed class IncrementalCompilationState
    {
        public Dictionary<SyntaxTree, Dictionary<VisibleValueScopeKey, ImmutableArray<VisibleValueDeclarationDescriptor>>> VisibleValueScopeDeclarations { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, ImmutableArray<VisibleValueDeclarationDescriptor>>> VisibleValueScopeDeclarationsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<NodeInterestSymbolKey, NodeInterestSymbolDescriptor>> NodeInterestSymbolDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, NodeInterestSymbolDescriptor>> NodeInterestSymbolDescriptorsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<ContextualBindingRootKey, ContextualBindingRootDescriptor>> ContextualBindingRootDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, ContextualBindingRootDescriptor>> ContextualBindingRootDescriptorsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<InterestBindingRootKey, InterestBindingRootDescriptor>> InterestBindingRootDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, InterestBindingRootDescriptor>> InterestBindingRootDescriptorsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<ExecutableOwnerKey, ExecutableOwnerDescriptor>> ExecutableOwnerDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<FunctionExpressionRebindRootKey, FunctionExpressionRebindRootDescriptor>> FunctionExpressionRebindRootDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, FunctionExpressionRebindRootDescriptor>> FunctionExpressionRebindRootDescriptorsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<BinderParentAnchorKey, BinderParentAnchorDescriptor>> BinderParentAnchorDescriptors { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, BinderParentAnchorDescriptor>> BinderParentAnchorDescriptorsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<ExecutableOwnerDescriptor, ImmutableArray<SemanticDiagnosticDescriptor>>> SemanticDiagnosticsByOwner { get; } = new();
        public Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, ImmutableArray<SemanticDiagnosticDescriptor>>> SemanticDiagnosticsByRelativeOwner { get; } = new();
    }

    internal void InitializeIncrementalState(IncrementalCompilationState? state) => _incrementalState = state;

    private static bool TryGetSyntaxOnlyExecutableOwnerDescriptor(SyntaxNode node, out ExecutableOwnerDescriptor descriptor)
    {
        if (IncrementalExecutableOwnerAnalyzer.FindSyntaxOwner(node) is { } owner)
        {
            descriptor = new ExecutableOwnerDescriptor(owner.Span, owner.Kind);
            return true;
        }

        descriptor = default;
        return false;
    }

    private static OwnerRelativeDescriptorKey RelativeKey(SyntaxNode node, ExecutableOwnerDescriptor owner)
    {
        var span = node.Span;
        return new OwnerRelativeDescriptorKey(owner, span.Start - owner.Span.Start, span.Length, node.Kind);
    }

    // Current results win, then exact transfers. Resolve the owner only on a relative lookup.
    private bool TryReadDescriptor<TKey, TValue>(
        SyntaxNode node, TKey key,
        ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<TKey, TValue>>? current,
        Dictionary<SyntaxTree, Dictionary<TKey, TValue>>? exact,
        Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, TValue>>? relative,
        out TValue value)
        where TKey : struct
        where TValue : struct
    {
        value = default;
        if (node.SyntaxTree is not { } tree)
            return false;

        if (current is not null && current.TryGetValue(tree, out var live) && live.TryGetValue(key, out value))
            return true;

        if (exact is not null && exact.TryGetValue(tree, out var reused) && reused.TryGetValue(key, out value))
            return true;

        return relative is not null && relative.TryGetValue(tree, out var entries) &&
               TryGetMatchedExecutableOwner(node, out var match) &&
               entries.TryGetValue(RelativeKey(node, match.CurrentOwner), out value);
    }

    private static void StoreDescriptor<TKey, TValue>(
        SyntaxNode node, TKey key, TValue value,
        ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<TKey, TValue>> current,
        ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, TValue>>? relative)
        where TKey : struct
        where TValue : struct
    {
        if (node.SyntaxTree is not { } tree)
            return;

        current.GetOrAdd(tree, static _ => new())[key] = value;
        if (relative is not null && TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var owner))
            relative.GetOrAdd(tree, static _ => new())[RelativeKey(node, owner)] = value;
    }

    internal bool TryGetVisibleValueScopeDeclarations(SyntaxNode scopeNode, out ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
        => TryReadDescriptor(scopeNode, new VisibleValueScopeKey(scopeNode.Span, scopeNode.Kind), _descriptorState.VisibleValueScopeDeclarations,
            _incrementalState?.VisibleValueScopeDeclarations, _incrementalState?.VisibleValueScopeDeclarationsByOwner, out declarations);

    internal void StoreVisibleValueScopeDeclarations(SyntaxNode scopeNode, ImmutableArray<VisibleValueDeclarationDescriptor> declarations)
        => StoreDescriptor(scopeNode, new VisibleValueScopeKey(scopeNode.Span, scopeNode.Kind), declarations,
            _descriptorState.VisibleValueScopeDeclarations, _descriptorState.VisibleValueScopeDeclarationsByOwner);

    internal bool HasTransferredVisibleValueScopeDeclarationsForTesting(SyntaxNode scopeNode)
        => TryReadDescriptor(scopeNode, new VisibleValueScopeKey(scopeNode.Span, scopeNode.Kind), null,
            _incrementalState?.VisibleValueScopeDeclarations, _incrementalState?.VisibleValueScopeDeclarationsByOwner, out _);

    internal bool TryGetNodeInterestSymbolDescriptor(SyntaxNode node, out NodeInterestSymbolDescriptor descriptor)
        => TryReadDescriptor(node, new NodeInterestSymbolKey(node.Span, node.Kind), _descriptorState.NodeInterestSymbolDescriptors,
            _incrementalState?.NodeInterestSymbolDescriptors, _incrementalState?.NodeInterestSymbolDescriptorsByOwner, out descriptor);

    internal void StoreNodeInterestSymbolDescriptor(SyntaxNode node, NodeInterestSymbolDescriptor descriptor)
        => StoreDescriptor(node, new NodeInterestSymbolKey(node.Span, node.Kind), descriptor,
            _descriptorState.NodeInterestSymbolDescriptors, _descriptorState.NodeInterestSymbolDescriptorsByOwner);

    internal bool HasTransferredNodeInterestSymbolDescriptorForTesting(SyntaxNode node)
        => TryReadDescriptor(node, new NodeInterestSymbolKey(node.Span, node.Kind), null,
            _incrementalState?.NodeInterestSymbolDescriptors, _incrementalState?.NodeInterestSymbolDescriptorsByOwner, out _);

    internal bool TryGetContextualBindingRootDescriptor(SyntaxNode node, out ContextualBindingRootDescriptor descriptor)
        => TryReadDescriptor(node, new ContextualBindingRootKey(node.Span, node.Kind), _descriptorState.ContextualBindingRootDescriptors,
            _incrementalState?.ContextualBindingRootDescriptors, _incrementalState?.ContextualBindingRootDescriptorsByOwner, out descriptor);

    internal void StoreContextualBindingRootDescriptor(SyntaxNode node, ContextualBindingRootDescriptor descriptor)
        => StoreDescriptor(node, new ContextualBindingRootKey(node.Span, node.Kind), descriptor,
            _descriptorState.ContextualBindingRootDescriptors, _descriptorState.ContextualBindingRootDescriptorsByOwner);

    internal bool HasTransferredContextualBindingRootDescriptorForTesting(SyntaxNode node)
        => TryReadDescriptor(node, new ContextualBindingRootKey(node.Span, node.Kind), null,
            _incrementalState?.ContextualBindingRootDescriptors, _incrementalState?.ContextualBindingRootDescriptorsByOwner, out _);

    internal bool TryGetInterestBindingRootDescriptor(SyntaxNode node, out InterestBindingRootDescriptor descriptor)
        => TryReadDescriptor(node, new InterestBindingRootKey(node.Span, node.Kind), _descriptorState.InterestBindingRootDescriptors,
            _incrementalState?.InterestBindingRootDescriptors, _incrementalState?.InterestBindingRootDescriptorsByOwner, out descriptor);

    internal void StoreInterestBindingRootDescriptor(SyntaxNode node, InterestBindingRootDescriptor descriptor)
        => StoreDescriptor(node, new InterestBindingRootKey(node.Span, node.Kind), descriptor,
            _descriptorState.InterestBindingRootDescriptors, _descriptorState.InterestBindingRootDescriptorsByOwner);

    internal bool HasTransferredInterestBindingRootDescriptorForTesting(SyntaxNode node)
        => TryReadDescriptor(node, new InterestBindingRootKey(node.Span, node.Kind), null,
            _incrementalState?.InterestBindingRootDescriptors, _incrementalState?.InterestBindingRootDescriptorsByOwner, out _);

    internal bool TryGetExecutableOwnerDescriptor(SyntaxNode node, out ExecutableOwnerDescriptor descriptor)
        => TryReadDescriptor(node, new ExecutableOwnerKey(node.Span, node.Kind), _descriptorState.ExecutableOwnerDescriptors,
            _incrementalState?.ExecutableOwnerDescriptors, null, out descriptor);

    internal void StoreExecutableOwnerDescriptor(SyntaxNode node, ExecutableOwnerDescriptor descriptor)
        => StoreDescriptor(node, new ExecutableOwnerKey(node.Span, node.Kind), descriptor,
            _descriptorState.ExecutableOwnerDescriptors, null);

    internal bool TryGetFunctionExpressionRebindRootDescriptor(FunctionExpressionSyntax functionExpression, out FunctionExpressionRebindRootDescriptor descriptor)
        => TryReadDescriptor(functionExpression, new FunctionExpressionRebindRootKey(functionExpression.Span, functionExpression.Kind), _descriptorState.FunctionExpressionRebindRootDescriptors,
            _incrementalState?.FunctionExpressionRebindRootDescriptors, _incrementalState?.FunctionExpressionRebindRootDescriptorsByOwner, out descriptor);

    internal void StoreFunctionExpressionRebindRootDescriptor(FunctionExpressionSyntax functionExpression, FunctionExpressionRebindRootDescriptor descriptor)
        => StoreDescriptor(functionExpression, new FunctionExpressionRebindRootKey(functionExpression.Span, functionExpression.Kind), descriptor,
            _descriptorState.FunctionExpressionRebindRootDescriptors, _descriptorState.FunctionExpressionRebindRootDescriptorsByOwner);

    internal bool HasTransferredFunctionExpressionRebindRootDescriptorForTesting(FunctionExpressionSyntax functionExpression)
        => TryReadDescriptor(functionExpression, new FunctionExpressionRebindRootKey(functionExpression.Span, functionExpression.Kind), null,
            _incrementalState?.FunctionExpressionRebindRootDescriptors, _incrementalState?.FunctionExpressionRebindRootDescriptorsByOwner, out _);

    internal bool TryGetBinderParentAnchorDescriptor(SyntaxNode node, out BinderParentAnchorDescriptor descriptor)
        => TryReadDescriptor(node, new BinderParentAnchorKey(node.Span, node.Kind), _descriptorState.BinderParentAnchorDescriptors,
            _incrementalState?.BinderParentAnchorDescriptors, _incrementalState?.BinderParentAnchorDescriptorsByOwner, out descriptor);

    internal void StoreBinderParentAnchorDescriptor(SyntaxNode node, BinderParentAnchorDescriptor descriptor)
        => StoreDescriptor(node, new BinderParentAnchorKey(node.Span, node.Kind), descriptor,
            _descriptorState.BinderParentAnchorDescriptors, _descriptorState.BinderParentAnchorDescriptorsByOwner);

    internal bool HasTransferredBinderParentAnchorDescriptorForTesting(SyntaxNode node)
        => TryReadDescriptor(node, new BinderParentAnchorKey(node.Span, node.Kind), null,
            _incrementalState?.BinderParentAnchorDescriptors, _incrementalState?.BinderParentAnchorDescriptorsByOwner, out _);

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
        return node.SyntaxTree is { } tree && _descriptorState.ChangedExecutableOwnerDescriptors.TryGetValue(tree, out var descriptors) &&
               descriptors.Contains(new ExecutableOwnerDescriptor(node.Span, node.Kind));
    }

    internal bool TryGetExecutableOwnerChange(
        SyntaxNode node,
        out OwnerRelativeTextChange change)
    {
        change = default;
        return node.SyntaxTree is { } tree && _descriptorState.ExecutableOwnerChanges.TryGetValue(tree, out var changes) &&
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

    internal bool TryGetMatchedExecutableOwner(SyntaxNode node, out MatchedExecutableOwner match)
    {
        match = default;
        return node.SyntaxTree is { } tree &&
               _descriptorState.MatchedExecutableOwners.TryGetValue(tree, out var matches) &&
               TryGetSyntaxOnlyExecutableOwnerDescriptor(node, out var owner) &&
               matches.TryGetValue(owner, out match);
    }

    internal bool TryGetSemanticDiagnosticDescriptors(SyntaxNode owner, out ImmutableArray<SemanticDiagnosticDescriptor> descriptors)
    {
        descriptors = default;
        return TryGetSyntaxOnlyExecutableOwnerDescriptor(owner, out var key) &&
               TryReadDescriptor(owner, key, _descriptorState.SemanticDiagnosticsByOwner,
                   _incrementalState?.SemanticDiagnosticsByOwner, _incrementalState?.SemanticDiagnosticsByRelativeOwner, out descriptors);
    }

    internal void StoreSemanticDiagnosticDescriptors(SyntaxNode owner, ImmutableArray<SemanticDiagnosticDescriptor> descriptors)
    {
        if (owner.SyntaxTree is not { } tree || !TryGetSyntaxOnlyExecutableOwnerDescriptor(owner, out var key))
            return;

        _descriptorState.SemanticDiagnosticsByOwner.GetOrAdd(tree, static _ => new())[key] = descriptors;
        var relativeKey = new OwnerRelativeDescriptorKey(key, 0, key.Span.Length, key.Kind);
        _descriptorState.SemanticDiagnosticsByRelativeOwner.GetOrAdd(tree, static _ => new())[relativeKey] = descriptors;
    }

    internal bool HasTransferredSemanticDiagnosticsForTesting(SyntaxNode owner)
        => TryGetSyntaxOnlyExecutableOwnerDescriptor(owner, out var key) &&
           TryReadDescriptor(owner, key, null,
               _incrementalState?.SemanticDiagnosticsByOwner, _incrementalState?.SemanticDiagnosticsByRelativeOwner, out _);
}
