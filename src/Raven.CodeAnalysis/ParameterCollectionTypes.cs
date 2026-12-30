using System.Diagnostics.CodeAnalysis;

namespace Raven.CodeAnalysis;

internal static class ParameterCollectionTypes
{
    internal static bool TryGetElementType(TypeSymbol paramsTypeInput, [NotNullWhen(true)] out TypeSymbol? elementType)
    {
        var paramsType = paramsTypeInput.GetNonNullableType();

        if (paramsType is ArrayTypeSymbol { IsSZArray: true } arrayType)
        {
            elementType = arrayType.ElementType;
            return true;
        }

        elementType = paramsType is NamedTypeSymbol named
            ? CollectionElementInference.EnumerableElement(named)
            : null;
        return elementType is not null;
    }
}
