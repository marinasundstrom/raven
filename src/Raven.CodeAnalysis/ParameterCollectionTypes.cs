using System.Diagnostics.CodeAnalysis;

namespace Raven.CodeAnalysis;

internal static class ParameterCollectionTypes
{
    internal static bool TryGetElementType(TypeSymbol paramsTypeInput, [NotNullWhen(true)] out TypeSymbol? elementType)
    {
        var paramsType = paramsTypeInput.GetNonNullableType();

        if (paramsType is ArrayTypeSymbol { Rank: 1 } arrayType)
        {
            elementType = arrayType.ElementType;
            return true;
        }

        if (paramsType is NamedTypeSymbol namedType)
        {
            if (namedType.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T &&
                namedType.TypeArguments.Length == 1)
            {
                elementType = namedType.TypeArguments[0];
                return true;
            }

            var definition = namedType.OriginalDefinition ?? namedType;
            if (IsEnumerableDefinition(definition) &&
                namedType.TypeArguments.Length == 1)
            {
                elementType = namedType.TypeArguments[0];
                return true;
            }

            foreach (var iface in namedType.AllInterfaces)
            {
                if (iface.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T &&
                    iface.TypeArguments.Length == 1)
                {
                    elementType = iface.TypeArguments[0];
                    return true;
                }

                var ifaceDefinition = iface.OriginalDefinition ?? iface;
                if (IsEnumerableDefinition(ifaceDefinition) &&
                    iface.TypeArguments.Length == 1)
                {
                    elementType = iface.TypeArguments[0];
                    return true;
                }
            }
        }

        elementType = null;
        return false;
    }

    private static bool IsEnumerableDefinition(TypeSymbol definition)
        => definition.MetadataName == "IEnumerable`1" && definition.ContainingNamespace is
        {
            Name: "Generic",
            ContainingNamespace:
            {
                Name: "Collections",
                ContainingNamespace:
                {
                    Name: "System",
                    ContainingNamespace.IsGlobalNamespace: true
                }
            }
        };
}
