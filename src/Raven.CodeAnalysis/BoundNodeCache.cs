using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class BoundNodeCache
{
    internal readonly record struct Entry(BoundNode Bound, bool NonReporting);

    private readonly ConcurrentDictionary<SyntaxNode, Entry> _ordinary = new();
    private readonly ConcurrentDictionary<SyntaxNode, ConcurrentDictionary<TypeSymbol, Entry>> _contextual = new(ReferenceEqualityComparer.Instance);
    private readonly ConcurrentDictionary<SyntaxNode, BoundNode> _lowered = new();

    internal BoundSyntaxMap Syntax { get; } = new();

    internal IEnumerable<SyntaxNode> SourceNodes => _ordinary.Keys.Concat(_contextual.Keys);

    internal bool IsNonReporting(SyntaxNode node) => _ordinary.TryGetValue(node, out var entry) && entry.NonReporting;

    internal BoundNode? Get(SyntaxNode node, TypeSymbol? targetType, bool collectingDiagnostics)
    {
        Entry entry;
        if (targetType is null)
        {
            if (!_ordinary.TryGetValue(node, out entry))
                return null;
        }
        else if (!_contextual.TryGetValue(node, out var targets) || !targets.TryGetValue(targetType, out entry))
        {
            return null;
        }

        return collectingDiagnostics && entry.NonReporting ? null : entry.Bound;
    }

    internal Entry Store(SyntaxNode node, BoundNode bound, TypeSymbol? targetType, bool nonReporting)
    {
        // Publish the diagnostic status with the selected binding, even on a retry.
        var incoming = new Entry(bound, nonReporting);
        var selected = targetType is null
            ? _ordinary.AddOrUpdate(node, static (_, value) => value, static (_, old, value) => Select(old, value), incoming)
            : _contextual.GetOrAdd(node, static _ => new ConcurrentDictionary<TypeSymbol, Entry>(1, 1, SymbolEqualityComparer.Default))
                .AddOrUpdate(targetType, static (_, value) => value, static (_, old, value) => Select(old, value), incoming);
        Syntax.RegisterOriginal(selected.Bound, node);
        return selected;
    }

    private static Entry Select(Entry existing, Entry incoming)
        => IsError(incoming.Bound) && !IsError(existing.Bound) ? existing : incoming;

    private static bool IsError(BoundNode node) =>
        node is BoundErrorExpression or BoundExpression { Type.TypeKind: TypeKind.Error };

    internal BoundNode? GetLowered(SyntaxNode node) => _lowered.TryGetValue(node, out var bound) ? bound : null;

    internal void StoreLowered(SyntaxNode node, BoundNode bound)
    {
        _lowered[node] = bound;
        Syntax.RegisterLowered(bound, node, replaceRoot: true);
    }

    internal void Remove(SyntaxNode node)
    {
        if (_ordinary.TryRemove(node, out var bound))
            Syntax.RemoveOriginal(bound.Bound);

        if (_contextual.TryRemove(node, out var targets))
        {
            foreach (var target in targets)
                Syntax.RemoveOriginal(target.Value.Bound);
        }

        if (_lowered.TryRemove(node, out var lowered))
            Syntax.RemoveLowered(lowered);
    }
}
