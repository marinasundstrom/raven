using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class BoundSyntaxMap
{
    private readonly record struct ChildProperty(PropertyInfo Property, object? DefaultArray);

    private static readonly ConcurrentDictionary<Type, ChildProperty[]> s_childProperties = new();
    private readonly ConcurrentDictionary<BoundNode, SyntaxNode> _original = new(ReferenceEqualityComparer.Instance);
    private readonly ConcurrentDictionary<BoundNode, SyntaxNode> _lowered = new(ReferenceEqualityComparer.Instance);

    internal void RegisterOriginal(BoundNode node, SyntaxNode syntax) => _original[node] = syntax;

    internal void RemoveOriginal(BoundNode node) => _original.TryRemove(node, out _);

    internal void RemoveLowered(BoundNode node) => _lowered.TryRemove(node, out _);

    internal SyntaxNode? GetOriginalSyntax(BoundNode? node) =>
        node is not null && _original.TryGetValue(node, out var syntax) ? syntax : null;

    internal SyntaxNode? GetSyntax(BoundNode? node) =>
        GetOriginalSyntax(node) ?? (node is not null && _lowered.TryGetValue(node, out var syntax) ? syntax : null);

    internal BoundNode? Find(BoundNode root, SyntaxNode target)
    {
        var pending = new List<BoundNode> { root };
        var visited = new HashSet<BoundNode>(ReferenceEqualityComparer.Instance);
        while (pending.Count != 0)
        {
            var index = pending.Count - 1;
            var current = pending[index];
            pending.RemoveAt(index);
            if (!visited.Add(current))
                continue;

            var syntax = GetSyntax(current);
            if (ReferenceEquals(syntax, target) ||
                (syntax is not null && syntax.Kind == target.Kind && syntax.Span == target.Span &&
                 ReferenceEquals(syntax.SyntaxTree, target.SyntaxTree)))
                return current;

            AppendChildren(current, pending);
        }

        return null;
    }

    private readonly record struct Frame(BoundNode Node, int Next, int Start, SyntaxNode? Best);

    internal void RegisterLowered(BoundNode root, SyntaxNode fallback, bool replaceRoot = false)
    {
        if (replaceRoot)
            _lowered[root] = fallback;
        else
            _lowered.TryAdd(root, fallback);

        // Each frame owns a suffix of the same list. Resolve children before
        // their parent without recursing or allocating an iterator per node.
        var children = new List<BoundNode>();
        AppendChildren(root, children);
        if (children.Count == 0)
            return;

        var frames = new Stack<Frame>();
        var resolving = new HashSet<BoundNode>(ReferenceEqualityComparer.Instance);
        var index = 0;
        SyntaxNode? best = null;
        while (true)
        {
            SyntaxNode candidate;
            if (index < children.Count)
            {
                var node = children[index++];
                if (_lowered.TryGetValue(node, out var lowered))
                    candidate = lowered;
                else if (_original.TryGetValue(node, out var original))
                    candidate = _lowered.GetOrAdd(node, original);
                else if (!resolving.Add(node))
                    candidate = fallback;
                else
                {
                    frames.Push(new Frame(node, index, children.Count, best));
                    index = children.Count;
                    best = null;
                    AppendChildren(node, children);
                    continue;
                }
            }
            else
            {
                if (frames.Count == 0)
                    return;

                var frame = frames.Pop();
                resolving.Remove(frame.Node);
                candidate = _lowered.GetOrAdd(frame.Node, best ?? fallback);
                children.RemoveRange(frame.Start, children.Count - frame.Start);
                index = frame.Next;
                best = frame.Best;
            }

            if (frames.Count != 0 && (best is null || Prefer(candidate, best, fallback)))
                best = candidate;
        }
    }

    private static bool Prefer(SyntaxNode candidate, SyntaxNode current, SyntaxNode fallback)
    {
        var outer = fallback.Span;
        var left = candidate.Span;
        var right = current.Span;
        if (left == outer || right == outer)
            return left != outer;

        var leftInside = outer.Start <= left.Start && left.End <= outer.End;
        var rightInside = outer.Start <= right.Start && right.End <= outer.End;
        if (leftInside != rightInside)
            return leftInside;

        return left.Length != right.Length ? left.Length > right.Length : left.Start < right.Start;
    }

    private static ChildProperty[] GetChildProperties(Type type)
    {
        var result = new List<ChildProperty>();
        foreach (var property in type.GetProperties(BindingFlags.Instance | BindingFlags.Public))
        {
            var valueType = property.PropertyType;
            if (property.GetIndexParameters().Length != 0 ||
                (!typeof(BoundNode).IsAssignableFrom(valueType) && !typeof(IEnumerable<BoundNode>).IsAssignableFrom(valueType)))
                continue;

            // Default immutable arrays represent absent children but throw on enumeration.
            // Cache the boxed default once for this closed property type.
            var defaultArray = valueType.IsGenericType && valueType.GetGenericTypeDefinition() == typeof(ImmutableArray<>)
                ? Activator.CreateInstance(valueType)
                : null;
            result.Add(new ChildProperty(property, defaultArray));
        }

        return result.ToArray();
    }

    private static void AppendChildren(BoundNode node, List<BoundNode> children)
    {
        var properties = s_childProperties.GetOrAdd(node.GetType(), GetChildProperties);
        foreach (var entry in properties)
        {
            switch (entry.Property.GetValue(node))
            {
                case BoundNode child:
                    children.Add(child);
                    break;
                case IEnumerable<BoundNode> items when entry.DefaultArray is null || !entry.DefaultArray.Equals(items):
                    foreach (var item in items)
                    {
                        if (item is not null)
                            children.Add(item);
                    }
                    break;
            }
        }
    }
}
