using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal Dictionary<Binder, List<SyntaxNode>> CollectBinderTreeNodes()
    {
        var result = new Dictionary<Binder, List<SyntaxNode>>();
        foreach (var (node, binder) in _binderCache)
        {
            if (!result.TryGetValue(binder, out var nodes))
                result.Add(binder, nodes = []);
            nodes.Add(node);
        }

        return result;
    }

    private IEnumerable<Binder> EnumerateDiagnosticBinders()
    {
        // A top-level executable binder can replace the compilation-unit binder in
        // the cache. Its parent still owns declaration diagnostics.
        var seen = new HashSet<Binder>(ReferenceEqualityComparer.Instance);
        foreach (var binder in _binderCache.Values)
        {
            for (var current = binder; current is not null && seen.Add(current); current = current.ParentBinder)
                yield return current;
        }
    }

    private IEnumerable<Diagnostic> EnumerateBinderDiagnostics(CancellationToken cancellationToken)
    {
        foreach (var binder in EnumerateDiagnosticBinders())
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (binder.Diagnostics.IsEmpty)
                continue;

            foreach (var diagnostic in binder.Diagnostics.AsEnumerable())
            {
                cancellationToken.ThrowIfCancellationRequested();
                yield return diagnostic;
            }
        }
    }

    private ImmutableArray<Diagnostic> CollectBinderDiagnosticsForOwner(SyntaxNode owner, CancellationToken cancellationToken)
    {
        ImmutableArray<Diagnostic>.Builder? builder = null;
        foreach (var diagnostic in EnumerateBinderDiagnostics(cancellationToken))
        {
            if (BelongsToOwner(diagnostic, owner))
                (builder ??= ImmutableArray.CreateBuilder<Diagnostic>()).Add(diagnostic);
        }

        return builder?.ToImmutable() ?? ImmutableArray<Diagnostic>.Empty;
    }

    private void AppendOwnerDiagnostics(
        SyntaxNode[] outerOwners,
        SyntaxNode[] ownersToBind,
        ImmutableArray<Diagnostic>.Builder diagnostics,
        CancellationToken cancellationToken)
    {
        var groups = new Dictionary<SyntaxNode, ImmutableArray<Diagnostic>.Builder>(ReferenceEqualityComparer.Instance);
        if (ownersToBind.Length > 0)
        {
            foreach (var diagnostic in EnumerateBinderDiagnostics(cancellationToken))
            {
                foreach (var owner in ownersToBind)
                {
                    if (!BelongsToOwner(diagnostic, owner))
                        continue;

                    if (!groups.TryGetValue(owner, out var group))
                        groups.Add(owner, group = ImmutableArray.CreateBuilder<Diagnostic>());

                    group.Add(diagnostic);
                    break;
                }
            }
        }

        foreach (var owner in outerOwners)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (!TryGetCachedBoundDiagnostics(owner, out var cached))
            {
                // A checked owner with no diagnostics is still a cache hit.
                cached = groups.TryGetValue(owner, out var group) ? group.ToImmutable() : ImmutableArray<Diagnostic>.Empty;
                StoreBoundDiagnostics(owner, cached);
            }

            diagnostics.AddRange(cached);
        }
    }

    private static bool BelongsToOwner(Diagnostic diagnostic, SyntaxNode owner)
        => ReferenceEquals(diagnostic.Location.SourceTree, owner.SyntaxTree) &&
           owner.Span.IntersectsWith(diagnostic.Location.SourceSpan);

    private void ClearExecutableDiagnostics(TextSpan span, CancellationToken cancellationToken)
    {
        foreach (var binder in EnumerateDiagnosticBinders())
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (!ShouldPreserveBinderDiagnosticsDuringExecutableRebind(binder) && !binder.Diagnostics.IsEmpty)
                binder.Diagnostics.ClearDiagnostics(span);
        }

        // Ordinary and contextual caches can contain the same syntax node.
        var nodes = new HashSet<SyntaxNode>(ReferenceEqualityComparer.Instance);
        foreach (var node in _boundNodes.SourceNodes)
        {
            if (ReferenceEquals(node.SyntaxTree, SyntaxTree) && node.Span.IntersectsWith(span))
                nodes.Add(node);
        }

        foreach (var node in nodes)
            RemoveCachedBoundNode(node);

        ClearBoundDiagnostics(span);
    }

    private static bool ShouldPreserveBinderDiagnosticsDuringExecutableRebind(Binder binderState)
        => binderState is TypeMemberBinder
            or TypeDeclarationBinder
            or FunctionBinder
            or MacroBinder
            or ImportBinder
            or CompilationUnitBinder
            or NamespaceBinder;
}
