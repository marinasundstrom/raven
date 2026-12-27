using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnionLayout
{
    internal static bool UseExplicit(SourceUnionSymbol union)
    {
        if (union.IsGenericType)
            return false;

        var visited = new HashSet<TypeSymbol>(SymbolEqualityComparer.Default);
        if (FieldsContainReferences(union, visited))
            return false;

        foreach (var variant in union.DeclaredCaseTypes)
        {
            foreach (var parameter in variant.ConstructorParameters)
            {
                if (parameter.RefKind == RefKind.None && ContainsReference(parameter.Type, visited))
                    return false;
            }
        }

        return true;
    }

    private static bool FieldsContainReferences(NamedTypeSymbol type, HashSet<TypeSymbol> visited)
    {
        foreach (var member in type.GetMembers())
        {
            if (member is FieldSymbol { IsStatic: false } field && ContainsReference(field.Type, visited))
                return true;
        }

        return false;
    }

    private static bool ContainsReference(TypeSymbol? type, HashSet<TypeSymbol> visited)
    {
        // Box<int> and Box<string> can have different storage despite sharing a definition.
        if (type is null || !visited.Add(type))
            return false;

        if (type.IsReferenceType)
            return true;

        switch (type)
        {
            case TypeParameterSymbol or ArrayTypeSymbol or RefTypeSymbol or AddressTypeSymbol or PointerTypeSymbol:
                return true;
            case NullableTypeSymbol nullable:
                return ContainsReference(nullable.UnderlyingType, visited);
            case TupleTypeSymbol tuple:
                foreach (var element in tuple.TupleElements)
                {
                    if (ContainsReference(element.Type, visited))
                        return true;
                }
                return false;
            case NamedTypeSymbol { IsValueType: true } named:
                return FieldsContainReferences(named, visited);
            default:
                return false;
        }
    }
}
