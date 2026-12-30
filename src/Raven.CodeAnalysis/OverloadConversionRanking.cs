using System;
using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static class OverloadConversionRanking
{
    internal static string DescribeConversion(Conversion conversion)
    {
        if (!conversion.Exists)
            return "conversion does not exist";

        var parts = new List<string>();

        if (conversion.IsIdentity)
            parts.Add("identity");
        if (conversion.IsNumeric)
            parts.Add("numeric");
        if (conversion.IsReference)
            parts.Add("reference");
        if (conversion.IsBoxing)
            parts.Add("boxing");
        if (conversion.IsUnboxing)
            parts.Add("unboxing");
        if (conversion.IsPointer)
            parts.Add("pointer");
        if (conversion.IsUnion)
            parts.Add("union");
        if (conversion.IsUserDefined)
            parts.Add("user-defined");
        if (conversion.IsAlias)
            parts.Add("alias");

        var kind = parts.Count == 0 ? "implicit" : string.Join(", ", parts);
        return conversion.IsImplicit ? kind : $"explicit {kind}";
    }

    internal static int GetInheritanceDistance(TypeSymbol? derivedType, TypeSymbol baseType)
    {
        if (derivedType is not { } derived)
            return int.MaxValue;

        if (SymbolEqualityComparer.Default.Equals(derived, baseType))
            return 0;

        // Non-interface target: walk the BaseType chain (class hierarchy).
        if (baseType.TypeKind != TypeKind.Interface)
        {
            int distance = 1;
            var current = derived.BaseType;
            while (current is not null)
            {
                if (SymbolEqualityComparer.Default.Equals(current, baseType))
                    return distance;
                current = current.BaseType;
                distance++;
            }
            return int.MaxValue;
        }

        // Interface target: BFS over class bases and directly-declared interfaces.
        // Quick containment check first — if the interface isn't implemented at all, bail out.
        if (baseType is NamedTypeSymbol baseNamed &&
            !derived.AllInterfaces.Any(i => SymbolEqualityComparer.Default.Equals(i, baseNamed)))
        {
            return int.MaxValue;
        }

        var queue = new Queue<(TypeSymbol type, int depth)>();
        var visited = new HashSet<TypeSymbol>(SymbolEqualityComparer.Default);
        visited.Add(derived);
        queue.Enqueue((derived, 0));

        while (queue.Count > 0)
        {
            var (type, depth) = queue.Dequeue();
            if (SymbolEqualityComparer.Default.Equals(type, baseType))
                return depth;

            if (type.BaseType is { } parent && visited.Add(parent))
                queue.Enqueue((parent, depth + 1));

            foreach (var contract in type.Interfaces)
            {
                if (visited.Add(contract))
                    queue.Enqueue((contract, depth + 1));
            }
        }
        return int.MaxValue;
    }

    internal static int GetConversionScore(Conversion conversion)
    {
        if (!conversion.Exists)
            return int.MaxValue; // Not applicable, shouldn't occur during scoring

        if (conversion.IsIdentity)
            return 0;

        if (conversion.IsNumeric)
            return 1;

        if (conversion.IsPointer)
            return 1;

        if (conversion.IsReference)
            return 2;

        if (conversion.IsBoxing)
            return 3;

        if (conversion.IsUserDefined)
            return 4;

        if (conversion.IsUnboxing)
            return 5;

        return 10; // fallback or unspecified conversion
    }

}
