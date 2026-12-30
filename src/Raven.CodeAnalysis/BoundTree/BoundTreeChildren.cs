using System;
using System.Collections;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct BoundTreeChild(string? Name, BoundNode? Node, IReadOnlyList<BoundTreeChild>? Children)
{
    public bool IsGroup => Node is null;
}

internal static class BoundTreeChildren
{
    internal static List<BoundTreeChild> GetChildren(BoundNode node, bool includeChildPropertyNames, bool groupChildCollections, bool displayCollectionIndices)
    {
        var result = new List<BoundTreeChild>();
        var visited = new HashSet<object>(ReferenceEqualityComparer.Instance);
        foreach (var property in node.GetType().GetProperties(BindingFlags.Public | BindingFlags.Instance))
        {
            if (property.GetIndexParameters().Length != 0 || ShouldSkipProperty(property.Name))
                continue;

            var value = property.GetValue(node);
            if (groupChildCollections && value is IEnumerable and not string)
            {
                var group = new List<BoundTreeChild>();
                Append(value, visited, null, displayCollectionIndices, group);
                if (group.Count > 0)
                    result.Add(new(property.Name, null, group));
            }
            else
            {
                Append(value, visited, includeChildPropertyNames ? property.Name : null, displayCollectionIndices, result);
            }
        }

        return result;
    }

    private static void Append(object? value, HashSet<object> visited, string? name, bool indices, List<BoundTreeChild> result)
    {
        if (value is null or string)
            return;

        if (value is BoundNode node)
        {
            result.Add(new(name, node, null));
            return;
        }

        if (value is IEnumerable items)
        {
            if (IsDefaultImmutableArray(value))
                return;

            var index = 0;
            foreach (var item in items)
            {
                var itemName = indices ? $"{name}[{index}]" : name;
                Append(item, visited, itemName, indices, result);
                index++;
            }

            return;
        }

        var type = value.GetType();
        if (type.IsPrimitive || value is Enum or Symbol or TypeSymbol ||
            type.Namespace != typeof(BoundNode).Namespace ||
            !type.Name.StartsWith("Bound", StringComparison.Ordinal) || !visited.Add(value))
            return;

        // Preserve the original edge name through wrapper objects.
        foreach (var property in type.GetProperties(BindingFlags.Public | BindingFlags.Instance))
        {
            if (property.GetIndexParameters().Length != 0 || ShouldSkipProperty(property.Name))
                continue;

            Append(property.GetValue(value), visited, name, indices, result);
        }
    }

    internal static bool IsDefaultImmutableArray(object value)
    {
        var type = value.GetType();
        if (!type.IsGenericType || type.GetGenericTypeDefinition() != typeof(ImmutableArray<>))
            return false;

        return (bool)(type.GetProperty("IsDefault")?.GetValue(value) ?? false);
    }

    internal static bool ShouldSkipProperty(string propertyName)
        => propertyName is nameof(BoundExpression.Type)
            or nameof(BoundExpression.Symbol)
            or nameof(BoundExpression.Reason)
            or nameof(BoundStatement.Symbol);
}
