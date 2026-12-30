using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TrySelectDiagnosticOwners(SyntaxNode root, SyntaxNode[] allOwners,
        CancellationToken cancellationToken, out SyntaxNode[] ownersToBind)
    {
        var changed = new List<SyntaxNode>();
        foreach (var owner in allOwners)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (Compilation.IsChangedExecutableOwner(owner))
                changed.Add(owner);
        }

        // An empty successful plan lets the caller try transferring the entire document.
        ownersToBind = [];
        if (changed.Count == 0)
            return true;

        var keys = new HashSet<Compilation.ExecutableOwnerDescriptor>();
        var globals = new List<SyntaxNode>();
        var candidates = new List<SyntaxNode>(changed.Count);
        foreach (var owner in changed)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (changed.Count > 1 && CanTransferDiagnosticAncestor(owner, changed))
                continue;

            keys.Add(new Compilation.ExecutableOwnerDescriptor(owner.Span, owner.Kind));
            candidates.Add(owner);
            if (owner is GlobalStatementSyntax global)
                globals.Add(global);
        }

        var selected = new List<SyntaxNode>(candidates.Count);
        var seen = new HashSet<SyntaxNode>();
        foreach (var owner in candidates)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (HasChangedDiagnosticAncestor(owner, keys))
                continue;

            if (owner is not GlobalStatementSyntax && IsDiagnosticOwnerCovered(owner, globals, globals.Count))
                continue;

            if (seen.Add(owner))
                selected.Add(owner);
        }

        // Global statements affect the scope of subsequent statements, even if nested.
        foreach (var global in globals)
        {
            if (seen.Add(global))
                selected.Add(global);
        }

        if (selected.Count == 0)
            return false;

        if (globals.Count > 0)
            ExpandDiagnosticGlobals(root, selected, cancellationToken);

        var initialCount = selected.Count;
        foreach (var owner in allOwners)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (!IsDiagnosticOwnerCovered(owner, selected, initialCount) &&
                !Compilation.TryGetSemanticDiagnosticDescriptors(owner, out _))
                selected.Add(owner);
        }

        // A missing descriptor can add an enclosing body. Only traverse it once.
        if (selected.Count > initialCount)
        {
            candidates.Clear();
            foreach (var owner in selected)
            {
                cancellationToken.ThrowIfCancellationRequested();
                if (!IsDiagnosticOwnerCovered(owner, selected, selected.Count, excludeSelf: true))
                    candidates.Add(owner);
            }
            selected = candidates;
        }

        ownersToBind = selected.ToArray();
        return true;
    }

    private bool CanTransferDiagnosticAncestor(SyntaxNode owner, List<SyntaxNode> changed)
    {
        if (!Compilation.TryGetExecutableOwnerChange(owner, out var change) ||
            change.Kind is Compilation.OwnerRelativeChangeKind.SignatureOrDeclaration or Compilation.OwnerRelativeChangeKind.Unknown ||
            !Compilation.TryGetSemanticDiagnosticDescriptors(owner, out _))
            return false;

        var span = owner.Span;
        var edit = new TextSpan(span.Start + change.CurrentSpan.Start, change.CurrentSpan.Length);
        foreach (var candidate in changed)
        {
            if (ReferenceEquals(candidate, owner))
                continue;

            var nested = candidate.Span;
            if (nested.Start < span.Start || nested.End > span.End)
                continue;

            // An insertion immediately after a nested body can still extend it.
            if (edit.Start >= nested.Start && edit.End <= nested.End + (edit.Length == 0 ? 1 : 0))
                return true;
        }

        return false;
    }

    private static bool HasChangedDiagnosticAncestor(SyntaxNode owner, HashSet<Compilation.ExecutableOwnerDescriptor> keys)
    {
        foreach (var ancestor in owner.Ancestors())
        {
            if (IncrementalExecutableOwnerAnalyzer.IsExecutableOwnerNode(ancestor) &&
                keys.Contains(new Compilation.ExecutableOwnerDescriptor(ancestor.Span, ancestor.Kind)))
                return true;
        }

        return false;
    }

    private static void ExpandDiagnosticGlobals(SyntaxNode root, List<SyntaxNode> selected, CancellationToken cancellationToken)
    {
        var firstStart = int.MaxValue;
        var seen = new HashSet<Compilation.ExecutableOwnerDescriptor>();
        foreach (var owner in selected)
        {
            var span = owner.Span;
            if (owner is GlobalStatementSyntax)
                firstStart = Math.Min(firstStart, span.Start);

            seen.Add(new Compilation.ExecutableOwnerDescriptor(span, owner.Kind));
        }

        foreach (var node in root.DescendantNodesAndSelf())
        {
            if (node is not GlobalStatementSyntax global)
                continue;

            cancellationToken.ThrowIfCancellationRequested();
            var span = global.Span;
            if (span.Start >= firstStart && seen.Add(new Compilation.ExecutableOwnerDescriptor(span, global.Kind)))
                selected.Add(global);
        }
    }

    private static bool IsDiagnosticOwnerCovered(SyntaxNode owner, IReadOnlyList<SyntaxNode> covering, int count, bool excludeSelf = false)
    {
        var span = owner.Span;
        for (var i = 0; i < count; i++)
        {
            var candidate = covering[i];
            if (excludeSelf && ReferenceEquals(candidate, owner))
                continue;

            var outer = candidate.Span;
            if (outer.Start <= span.Start && outer.End >= span.End)
                return true;
        }

        return false;
    }

    private bool TryAppendTransferredDiagnostics(SyntaxNode[] allOwners, SyntaxNode[] ownersToBind,
        ImmutableArray<Diagnostic>.Builder diagnostics, CancellationToken cancellationToken)
    {
        foreach (var owner in allOwners)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (ownersToBind.Length > 0 && IsDiagnosticOwnerCovered(owner, ownersToBind, ownersToBind.Length))
                continue;

            if (!TryGetTransferredSemanticDiagnostics(owner, cancellationToken, out var transferred))
                return false;

            diagnostics.AddRange(transferred);
        }

        return true;
    }
}
