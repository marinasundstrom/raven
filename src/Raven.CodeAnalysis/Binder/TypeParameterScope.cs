using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static class TypeParameterScope
{
    internal static IReadOnlyDictionary<string, TypeSymbol> Collect(Symbol? owner,
        IReadOnlyDictionary<string, TypeSymbol>? substitutions = null, bool preferSubstitutions = true)
    {
        Dictionary<string, TypeSymbol>? map = null;
        for (var current = owner; current is not null; current = current.ContainingSymbol)
        {
            var parameters = current switch
            {
                MethodSymbol method => method.TypeParameters,
                NamedTypeSymbol type => type.TypeParameters,
                _ => default
            };

            if (!parameters.IsDefaultOrEmpty)
            {
                map ??= new Dictionary<string, TypeSymbol>(parameters.Length, StringComparer.Ordinal);
                foreach (var parameter in parameters)
                    map.TryAdd(parameter.Name, parameter);
            }

            // A direct case owns its own parameters, independently of the hierarchy root.
            if (current is NamedTypeSymbol nested && BlocksContainingParameters(nested))
                break;
        }

        if (substitutions is { Count: > 0 })
        {
            map ??= new Dictionary<string, TypeSymbol>(substitutions.Count, StringComparer.Ordinal);
            foreach (var pair in substitutions)
            {
                if (preferSubstitutions)
                    map[pair.Key] = pair.Value;
                else
                    map.TryAdd(pair.Key, pair.Value);
            }
        }

        return map is null ? ImmutableDictionary<string, TypeSymbol>.Empty : map;
    }

    internal static bool BlocksContainingParameters(NamedTypeSymbol type) =>
        type.ContainingType is { IsSealedHierarchy: true, IsGenericType: true } root && IsDirectCase(root, type);

    internal static bool IsDirectCase(NamedTypeSymbol root, NamedTypeSymbol member)
    {
        if (member.BaseType is NamedTypeSymbol baseType && HasDefinition(baseType, root))
            return true;

        foreach (var implemented in member.Interfaces)
            if (HasDefinition(implemented, root))
                return true;

        return false;
    }

    private static bool HasDefinition(NamedTypeSymbol type, NamedTypeSymbol root) =>
        SymbolEqualityComparer.Default.Equals(type.ConstructedFrom as NamedTypeSymbol ?? type, root);
}
