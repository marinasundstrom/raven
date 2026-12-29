using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal Dictionary<SyntaxNode, (Binder Binder, BoundNode Node)> CollectBoundTreeNodes(BoundTreeView view)
    {
        var cache = view == BoundTreeView.Lowered ? _loweredBoundNodeCache2 : _boundNodeCache2;
        if (cache.IsEmpty)
        {
            foreach (var node in SyntaxTree.GetRoot().DescendantNodesAndSelf())
            {
                if (node is not (StatementSyntax or ExpressionSyntax))
                    continue;

                try
                {
                    GetBoundNode(node, view);
                }
                catch
                {
                    // The debug printer should still render the nodes that could be bound.
                }
            }
        }

        return cache.ToDictionary(static entry => entry.Key, static entry => entry.Value);
    }
}

internal static class BoundTreeProjection
{
    internal static Dictionary<BoundNode, (SyntaxNode Syntax, Binder Binder)> BuildNodeToSyntaxMap(
        Dictionary<SyntaxNode, (Binder Binder, BoundNode Node)> cache)
    {
        var map = new Dictionary<BoundNode, (SyntaxNode Syntax, Binder Binder)>(ReferenceEqualityComparer.Instance);
        foreach (var (syntax, value) in cache)
        {
            if (map.TryAdd(value.Node, (syntax, value.Binder)) || value.Node is not BoundErrorExpression)
                continue;

            // A failed receiver can propagate to the entire call. Keep the
            // most specific origin and its binder regardless of cache order.
            var previous = map[value.Node].Syntax.Span;
            var span = syntax.Span;
            if (span.Length < previous.Length || (span.Length == previous.Length && span.Start < previous.Start))
                map[value.Node] = (syntax, value.Binder);
        }
        return map;
    }

    private readonly record struct Entry(TextSpan Span, Binder Binder, BoundNode Node);

    internal static List<BoundNode> GetSyntacticRootNodes(Dictionary<SyntaxNode, (Binder Binder, BoundNode Node)> cache)
    {
        var entries = new List<Entry>(cache.Count);
        foreach (var (syntax, value) in cache)
            entries.Add(new Entry(syntax.Span, value.Binder, value.Node));

        entries.Sort(static (left, right) =>
        {
            var start = left.Span.Start.CompareTo(right.Span.Start);
            if (start != 0)
                return start;

            var length = right.Span.Length.CompareTo(left.Span.Length);
            return length != 0 ? length : string.CompareOrdinal(left.Node.GetType().Name, right.Node.GetType().Name);
        });

        // Wider spans sort first at each start. Only the furthest end in the
        // same binder can hide this entry, and equal spans remain peers.
        var outer = new Dictionary<Binder, TextSpan>(ReferenceEqualityComparer.Instance);
        var unique = new HashSet<BoundNode>(ReferenceEqualityComparer.Instance);
        var roots = new List<BoundNode>();
        foreach (var entry in entries)
        {
            if (outer.TryGetValue(entry.Binder, out var span) && span.End >= entry.Span.End)
            {
                if (span != entry.Span)
                    continue;
            }
            else
            {
                outer[entry.Binder] = entry.Span;
            }

            if (unique.Add(entry.Node))
                roots.Add(entry.Node);
        }

        return roots;
    }
}
