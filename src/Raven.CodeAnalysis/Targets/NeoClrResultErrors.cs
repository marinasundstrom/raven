using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis.Targets;

internal static class NeoClrResultErrors
{
    internal static NamedTypeSymbol? Find(RuntimeContractServices compilation, NamedTypeSymbol carrier,
        TypeSymbol left, TypeSymbol right)
    {
        if (compilation.GetTypeByMetadataName("System.Result`2") is not { } result ||
            !SymbolEqualityComparer.Default.Equals(carrier.OriginalDefinition, result) ||
            compilation.GetTypeByMetadataName("System.Error") is not { } error)
            return null;

        var shared = new List<NamedTypeSymbol>();
        var candidates = new HashSet<NamedTypeSymbol>(Interfaces(right), SymbolEqualityComparer.Default);
        foreach (var contract in Interfaces(left))
        {
            if (candidates.Contains(contract) && Specializes(contract, error))
                shared.Add(contract);
        }

        // Two unrelated error interfaces must not be resolved by declaration order.
        foreach (var candidate in shared)
        {
            if (CoversAll(candidate, shared))
                return candidate;
        }
        return null;
    }

    private static IEnumerable<NamedTypeSymbol> Interfaces(TypeSymbol type) =>
        type is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract
            ? type.AllInterfaces.Prepend(contract)
            : type.AllInterfaces;

    private static bool Specializes(NamedTypeSymbol candidate, NamedTypeSymbol other) =>
        SymbolEqualityComparer.Default.Equals(candidate, other) ||
        candidate.AllInterfaces.Contains(other, SymbolEqualityComparer.Default);

    private static bool CoversAll(NamedTypeSymbol candidate, List<NamedTypeSymbol> shared)
    {
        foreach (var other in shared)
        {
            if (!Specializes(candidate, other))
                return false;
        }
        return true;
    }
}
