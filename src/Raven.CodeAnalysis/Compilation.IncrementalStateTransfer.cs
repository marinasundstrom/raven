using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal enum IncrementalReuse
    {
        None,
        MetadataOnly,
        Incremental
    }

    internal void InitializeIncrementalStateFrom(
        Compilation previousCompilation,
        IncrementalCompilationPlan plan)
    {
        switch (TransferIncrementalStateFrom(previousCompilation, plan))
        {
            case IncrementalReuse.MetadataOnly:
                AdoptMetadataReuseFrom(previousCompilation);
                break;
            case IncrementalReuse.Incremental:
                AdoptIncrementalReuseFrom(previousCompilation);
                TryReuseLocalMacroPartitionFrom(previousCompilation);
                break;
        }
    }

    internal IncrementalReuse TransferIncrementalStateFrom(
        Compilation previousCompilation,
        IncrementalCompilationPlan plan)
    {
        ArgumentNullException.ThrowIfNull(previousCompilation);

        var previous = previousCompilation.Options;
        if (Options.TargetPlatform != previous.TargetPlatform
            || Options.AllowNullableValueTypes != previous.AllowNullableValueTypes
            || Options.AllowArrayCovariance != previous.AllowArrayCovariance
            || Options.EnableIsNotNullNarrowing != previous.EnableIsNotNullNarrowing
            || Options.PropagateAsyncCancellation != previous.PropagateAsyncCancellation
            || Options.UseHeapAsyncStateMachines != previous.UseHeapAsyncStateMachines
            || Options.CaptureAsyncExceptions != previous.CaptureAsyncExceptions
            || Options.RuntimeDisposalContract != previous.RuntimeDisposalContract
            || Options.RuntimeFailureContract != previous.RuntimeFailureContract
            || Options.RuntimeSelfTypeContract != previous.RuntimeSelfTypeContract
            || Options.RuntimeUnitContract != previous.RuntimeUnitContract
            || Options.RuntimeTypeOfContract != previous.RuntimeTypeOfContract
            || Options.MetadataImportOptions != previous.MetadataImportOptions
            || Options.RuntimeIterationContract != previous.RuntimeIterationContract
            || Options.RuntimePropagationContract != previous.RuntimePropagationContract
            || Options.TargetCoreAssemblyName != previous.TargetCoreAssemblyName)
            return IncrementalReuse.None;

        // Recovery edits need fresh source binding, but unchanged reference metadata remains reusable.
        if (plan.RequiresFullSemanticRebind)
            return IncrementalReuse.MetadataOnly;

        var blockReusedDeclarationSensitiveState = plan.BlocksSemanticDiagnosticTransfer ||
            plan.ChangedSyntaxTrees.Any(static tree => tree.BlocksSemanticDiagnosticTransfer);
        InitializeIncrementalState(previousCompilation.CreateIncrementalState(
            plan.ReusedSyntaxTrees,
            plan.MatchedSyntaxTrees,
            blockReusedDeclarationSensitiveState));

        foreach (var changedTree in plan.ChangedSyntaxTrees)
        {
            RegisterChangedExecutableOwnerDescriptors(changedTree.CurrentTree, changedTree.ChangedOwners);
            RegisterMatchedExecutableOwners(changedTree.CurrentTree, changedTree.MatchedOwners);
            RegisterExecutableOwnerChanges(changedTree.CurrentTree, changedTree.OwnerChanges);

            if (changedTree.BlocksSemanticDiagnosticTransfer)
                RegisterSemanticDiagnosticTransferBlocked(changedTree.CurrentTree);
        }

        if (blockReusedDeclarationSensitiveState)
        {
            foreach (var syntaxTree in plan.ReusedSyntaxTrees)
                RegisterSemanticDiagnosticTransferBlocked(syntaxTree);
        }

        return IncrementalReuse.Incremental;
    }

    internal IncrementalCompilationState? CreateIncrementalState(
        ImmutableArray<SyntaxTree> reusedSyntaxTrees,
        ImmutableArray<IncrementalMatchedSyntaxTree> matchedSyntaxTrees,
        bool blockReusedDeclarationSensitiveState)
    {
        if (reusedSyntaxTrees.IsEmpty && matchedSyntaxTrees.IsEmpty)
            return null;

        var state = new IncrementalCompilationState();
        foreach (var tree in reusedSyntaxTrees)
        {
            CopyExact(tree, _descriptorState.ExecutableOwnerDescriptors,
                _incrementalState?.ExecutableOwnerDescriptors, state.ExecutableOwnerDescriptors);
            CopyExact(tree, _descriptorState.FunctionExpressionRebindRootDescriptors,
                _incrementalState?.FunctionExpressionRebindRootDescriptors, state.FunctionExpressionRebindRootDescriptors);
            CopyExact(tree, _descriptorState.BinderParentAnchorDescriptors,
                _incrementalState?.BinderParentAnchorDescriptors, state.BinderParentAnchorDescriptors);
            if (!blockReusedDeclarationSensitiveState)
            {
                CopyExact(tree, _descriptorState.VisibleValueScopeDeclarations,
                    _incrementalState?.VisibleValueScopeDeclarations, state.VisibleValueScopeDeclarations);
                CopyExact(tree, _descriptorState.NodeInterestSymbolDescriptors,
                    _incrementalState?.NodeInterestSymbolDescriptors, state.NodeInterestSymbolDescriptors);
                CopyExact(tree, _descriptorState.ContextualBindingRootDescriptors,
                    _incrementalState?.ContextualBindingRootDescriptors, state.ContextualBindingRootDescriptors);
                CopyExact(tree, _descriptorState.InterestBindingRootDescriptors,
                    _incrementalState?.InterestBindingRootDescriptors, state.InterestBindingRootDescriptors);
                CopyExact(tree, _descriptorState.SemanticDiagnosticsByOwner,
                    _incrementalState?.SemanticDiagnosticsByOwner, state.SemanticDiagnosticsByOwner);
            }
        }

        foreach (var tree in matchedSyntaxTrees)
        {
            // The owner analyzer matches each previous owner at most once.
            var owners = new Dictionary<ExecutableOwnerDescriptor, ExecutableOwnerDescriptor>(tree.Matches.Length);
            foreach (var pair in tree.Matches)
            {
                owners.Add(pair.PreviousOwner, pair.CurrentOwner);
                CopyDiagnostics(tree, pair, state);
            }

            CopyRelative(tree, owners, declarationSensitive: true, _descriptorState.VisibleValueScopeDeclarationsByOwner,
                _incrementalState?.VisibleValueScopeDeclarationsByOwner, state.VisibleValueScopeDeclarationsByOwner);
            CopyRelative(tree, owners, declarationSensitive: false, _descriptorState.NodeInterestSymbolDescriptorsByOwner,
                _incrementalState?.NodeInterestSymbolDescriptorsByOwner, state.NodeInterestSymbolDescriptorsByOwner);
            CopyRelative(tree, owners, declarationSensitive: true, _descriptorState.ContextualBindingRootDescriptorsByOwner,
                _incrementalState?.ContextualBindingRootDescriptorsByOwner, state.ContextualBindingRootDescriptorsByOwner);
            CopyRelative(tree, owners, declarationSensitive: true, _descriptorState.InterestBindingRootDescriptorsByOwner,
                _incrementalState?.InterestBindingRootDescriptorsByOwner, state.InterestBindingRootDescriptorsByOwner);
            CopyRelative(tree, owners, declarationSensitive: false, _descriptorState.FunctionExpressionRebindRootDescriptorsByOwner,
                _incrementalState?.FunctionExpressionRebindRootDescriptorsByOwner, state.FunctionExpressionRebindRootDescriptorsByOwner);
            CopyRelative(tree, owners, declarationSensitive: false, _descriptorState.BinderParentAnchorDescriptorsByOwner,
                _incrementalState?.BinderParentAnchorDescriptorsByOwner, state.BinderParentAnchorDescriptorsByOwner);
        }

        return HasTransferredState(state) ? state : null;
    }

    private static bool HasTransferredState(IncrementalCompilationState state)
        => state.ExecutableOwnerDescriptors.Count != 0 ||
            state.FunctionExpressionRebindRootDescriptors.Count != 0 ||
            state.BinderParentAnchorDescriptors.Count != 0 ||
            state.VisibleValueScopeDeclarations.Count != 0 ||
            state.NodeInterestSymbolDescriptors.Count != 0 ||
            state.ContextualBindingRootDescriptors.Count != 0 ||
            state.InterestBindingRootDescriptors.Count != 0 ||
            state.SemanticDiagnosticsByOwner.Count != 0 ||
            state.VisibleValueScopeDeclarationsByOwner.Count != 0 ||
            state.NodeInterestSymbolDescriptorsByOwner.Count != 0 ||
            state.ContextualBindingRootDescriptorsByOwner.Count != 0 ||
            state.InterestBindingRootDescriptorsByOwner.Count != 0 ||
            state.FunctionExpressionRebindRootDescriptorsByOwner.Count != 0 ||
            state.BinderParentAnchorDescriptorsByOwner.Count != 0 ||
            state.SemanticDiagnosticsByRelativeOwner.Count != 0;

    private static void CopyExact<TKey, TValue>(SyntaxTree tree,
        ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<TKey, TValue>> current,
        Dictionary<SyntaxTree, Dictionary<TKey, TValue>>? transferred,
        Dictionary<SyntaxTree, Dictionary<TKey, TValue>> destination)
        where TKey : struct where TValue : struct
    {
        if (transferred is not null && transferred.TryGetValue(tree, out var previous) && previous.Count != 0)
            destination[tree] = new(previous);

        if (!current.TryGetValue(tree, out var live) || live.IsEmpty)
            return;

        if (!destination.TryGetValue(tree, out var entries))
            destination[tree] = entries = new();

        foreach (var entry in live)
            entries[entry.Key] = entry.Value;
    }

    private static void CopyRelative<TValue>(IncrementalMatchedSyntaxTree tree,
        Dictionary<ExecutableOwnerDescriptor, ExecutableOwnerDescriptor> owners, bool declarationSensitive,
        ConcurrentDictionary<SyntaxTree, ConcurrentDictionary<OwnerRelativeDescriptorKey, TValue>> current,
        Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, TValue>>? transferred,
        Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, TValue>> destination)
        where TValue : struct
    {
        if (transferred is not null && transferred.TryGetValue(tree.PreviousTree, out var previous))
            RemapEntries(tree, owners, declarationSensitive, previous, destination);

        if (current.TryGetValue(tree.PreviousTree, out var live))
            RemapEntries(tree, owners, declarationSensitive, live, destination);
    }

    private static void RemapEntries<TValue>(IncrementalMatchedSyntaxTree tree,
        Dictionary<ExecutableOwnerDescriptor, ExecutableOwnerDescriptor> owners, bool declarationSensitive,
        IEnumerable<KeyValuePair<OwnerRelativeDescriptorKey, TValue>> entries,
        Dictionary<SyntaxTree, Dictionary<OwnerRelativeDescriptorKey, TValue>> destination)
        where TValue : struct
    {
        destination.TryGetValue(tree.CurrentTree, out var values);
        foreach (var entry in entries)
        {
            if (!owners.TryGetValue(entry.Key.Owner, out var owner))
                continue;

            OwnerRelativeTextChange? change = tree.OwnerChanges.TryGetValue(owner, out var edit) ? edit : null;
            OwnerRelativeDescriptorKey key;
            var keep = declarationSensitive
                ? IncrementalBindingStateTransferPolicy.TryRemapDeclarationSensitiveDescriptorKey(
                    entry.Key, tree.PreviousTree, tree.CurrentTree, owner, change, out key)
                : IncrementalBindingStateTransferPolicy.TryRemapOwnerRelativeDescriptorKey(
                    entry.Key, tree.PreviousTree, tree.CurrentTree, owner, change, out key);
            if (!keep)
                continue;

            values ??= new();
            values[key] = entry.Value;
        }

        if (values is not null)
            destination[tree.CurrentTree] = values;
    }

    private void CopyDiagnostics(IncrementalMatchedSyntaxTree tree, MatchedExecutableOwner pair, IncrementalCompilationState state)
    {
        // Select the latest result before checking eligibility. A rejected live result must mask older entries.
        var previous = pair.PreviousOwner;
        var key = new OwnerRelativeDescriptorKey(previous, 0, previous.Span.Length, previous.Kind);
        if (!TryReadOwnerDiagnostics(tree.PreviousTree, key, out var diagnostics))
            return;

        var owner = pair.CurrentOwner;
        if (tree.OwnerChanges.TryGetValue(owner, out var edit) &&
            (!diagnostics.IsEmpty || !HasChangedNestedOwner(tree.OwnerChanges, owner, edit)))
            return;

        if (!state.SemanticDiagnosticsByRelativeOwner.TryGetValue(tree.CurrentTree, out var entries))
            state.SemanticDiagnosticsByRelativeOwner[tree.CurrentTree] = entries = new();

        entries[new(owner, 0, owner.Span.Length, owner.Kind)] = diagnostics;
    }

    private bool TryReadOwnerDiagnostics(SyntaxTree tree, OwnerRelativeDescriptorKey key,
        out ImmutableArray<SemanticDiagnosticDescriptor> diagnostics)
    {
        diagnostics = default;
        return (_descriptorState.SemanticDiagnosticsByRelativeOwner.TryGetValue(tree, out var live) &&
                live.TryGetValue(key, out diagnostics)) ||
               (_incrementalState is { } state && state.SemanticDiagnosticsByRelativeOwner.TryGetValue(tree, out var previous) &&
                previous.TryGetValue(key, out diagnostics));
    }

    private static bool HasChangedNestedOwner(
        ImmutableDictionary<ExecutableOwnerDescriptor, OwnerRelativeTextChange> changes,
        ExecutableOwnerDescriptor owner, OwnerRelativeTextChange edit)
    {
        var start = owner.Span.Start + edit.CurrentSpan.Start;
        var end = start + edit.CurrentSpan.Length;
        foreach (var candidate in changes.Keys)
        {
            if (candidate == owner || !owner.Span.Contains(candidate.Span))
                continue;

            var limit = candidate.Span.End + (edit.CurrentSpan.Length == 0 ? 1 : 0);
            if (start >= candidate.Span.Start && end <= limit)
                return true;
        }

        return false;
    }
}
