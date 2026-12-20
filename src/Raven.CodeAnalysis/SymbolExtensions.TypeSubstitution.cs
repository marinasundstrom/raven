using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public static partial class SymbolExtensions
{
    internal static TypeSymbol SubstituteTypeParameters(
        TypeSymbol type,
        Dictionary<TypeParameterSymbol, TypeSymbol> map)
    {
        if (type is TypeParameterSymbol parameter &&
            map.TryGetValue(parameter, out var replacement))
        {
            return replacement;
        }

        if (type is NullableTypeSymbol nullableTypeSymbol)
        {
            var underlyingType = SubstituteTypeParameters(nullableTypeSymbol.UnderlyingType, map);

            if (!SymbolEqualityComparer.Default.Equals(underlyingType, nullableTypeSymbol.UnderlyingType))
                return underlyingType.ApplySubstitutedNullability(nullableTypeSymbol);

            return type;
        }

        if (type is RefTypeSymbol refType)
        {
            var substitutedElement = SubstituteTypeParameters(refType.ElementType, map);

            if (!SymbolEqualityComparer.Default.Equals(substitutedElement, refType.ElementType))
                return new RefTypeSymbol(substitutedElement);

            return type;
        }

        if (type is AddressTypeSymbol address)
        {
            var substitutedElement = SubstituteTypeParameters(address.ReferencedType, map);

            if (!SymbolEqualityComparer.Default.Equals(substitutedElement, address.ReferencedType))
                return new AddressTypeSymbolImplementation(substitutedElement);

            return type;
        }

        if (type is ArrayTypeSymbol arrayType)
        {
            var substitutedElement = SubstituteTypeParameters(arrayType.ElementType, map);

            if (!SymbolEqualityComparer.Default.Equals(substitutedElement, arrayType.ElementType))
                return new ArrayTypeSymbolImplementation(arrayType.BaseType, substitutedElement, arrayType.ContainingSymbol, arrayType.ContainingType, arrayType.ContainingNamespace, [], arrayType.Rank, arrayType.FixedLength);

            return type;
        }

        if (type is PointerTypeSymbol pointerType)
        {
            var substitutedElement = SubstituteTypeParameters(pointerType.PointedAtType, map);

            if (!SymbolEqualityComparer.Default.Equals(substitutedElement, pointerType.PointedAtType))
                return new PointerTypeSymbolImplementation(substitutedElement);

            return type;
        }

        if (type is StructuralFunctionSubstitution function)
            return function.Substitute(element => SubstituteTypeParameters(element, map));

        if (type is StructuralUnionTypeSymbol union)
            return TypeSubstitution.SubstituteStructuralUnion(union, element => SubstituteTypeParameters(element, map));

        if (type is IntersectionTypeSymbol intersection)
            return TypeSubstitution.SubstituteIntersection(intersection, element => SubstituteTypeParameters(element, map));

        if (type is TupleTypeSymbol tuple)
            return TypeSubstitution.SubstituteTupleElements(tuple, element => SubstituteTypeParameters(element, map));

        if (type is NamedTypeSymbol namedType)
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(namedType);
            if (typeArguments.IsDefaultOrEmpty)
                return type;

            TypeSymbol[]? substitutedArguments = null;
            for (var i = 0; i < typeArguments.Length; i++)
            {
                var original = typeArguments[i];
                var substituted = SubstituteTypeParameters(original, map);
                if (SymbolEqualityComparer.Default.Equals(original, substituted))
                    continue;

                substitutedArguments ??= typeArguments.ToArray();
                substitutedArguments[i] = substituted;
            }

            if (substitutedArguments is null)
                return type;

            return TypeSubstitution.GetDefinitionForSubstitution(namedType).Construct(substitutedArguments);
        }

        return type;
    }

}
