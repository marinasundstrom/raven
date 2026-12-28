using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class InvocationTypeInference
{
    internal static TypeSymbol ParameterType(MethodSymbol method, int index, BoundExpression? receiver, TypeSymbol? pipe = null)
    {
        var parameters = method.Parameters;
        var type = parameters[index].Type;
        var source = receiver?.Type;
        if (method.IsExtensionMethod)
        {
            if (source is null)
                return type;
            var pattern = method.GetExtensionReceiverType() ?? parameters[0].Type;
            return pattern.TypeKind == TypeKind.Error ? type : Apply(pattern, source, type);
        }

        // A pipe supplies parameter zero. An ordinary instance can instead close
        // the containing type of a callback such as Result<T, E>.MapError.
        if (pipe is not null && !method.TypeParameters.IsDefaultOrEmpty &&
            TryApply(parameters[0].Type, pipe, type, out var inferred))
            return inferred;

        if (source is not null && method.ContainingType is NamedTypeSymbol owner &&
            !TypeSubstitution.GetShallowTypeArguments(owner).IsDefaultOrEmpty)
            return Apply(owner, source, type);

        return type;
    }

    private static TypeSymbol Apply(TypeSymbol pattern, TypeSymbol source, TypeSymbol type) =>
        TryApply(pattern, source, type, out var result) ? result : type;

    private static bool TryApply(TypeSymbol pattern, TypeSymbol source, TypeSymbol type, out TypeSymbol result)
    {
        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        var matched = ExtensionReceiverInference.Exact.TryUnify(pattern, source, map);
        result = matched && map.Count != 0 ? Substitute(type, map) : type;
        return matched;
    }

    internal static TypeSymbol Substitute(
        TypeSymbol type,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        if (type is TypeParameterSymbol parameter &&
            substitutions.TryGetValue(parameter, out var replacement))
        {
            return replacement;
        }

        if (type is TypeParameterSymbol unmatchedParameter &&
            TypeSubstitution.TryGetEquivalentTypeParameterSubstitution(unmatchedParameter, substitutions, out var equivalentReplacement))
        {
            return equivalentReplacement;
        }

        if (type is NullableTypeSymbol nullableType)
        {
            var substituted = Substitute(nullableType.UnderlyingType, substitutions);
            return SymbolEqualityComparer.Default.Equals(substituted, nullableType.UnderlyingType)
                ? type
                : substituted.ApplySubstitutedNullability(nullableType);
        }

        if (type is RefTypeSymbol refType)
        {
            var substituted = Substitute(refType.ElementType, substitutions);
            return SymbolEqualityComparer.Default.Equals(substituted, refType.ElementType)
                ? type
                : new RefTypeSymbol(substituted);
        }

        if (type is AddressTypeSymbol addressType)
        {
            var substituted = Substitute(addressType.ReferencedType, substitutions);
            return SymbolEqualityComparer.Default.Equals(substituted, addressType.ReferencedType)
                ? type
                : new AddressTypeSymbolImplementation(substituted);
        }

        if (type is ArrayTypeSymbol arrayType)
        {
            var substituted = Substitute(arrayType.ElementType, substitutions);
            return SymbolEqualityComparer.Default.Equals(substituted, arrayType.ElementType)
                ? type
                : ArrayTypeSymbolImplementation.WithElement(arrayType, substituted);
        }

        if (type is PointerTypeSymbol pointer)
        {
            var substituted = Substitute(pointer.PointedAtType, substitutions);
            return SymbolEqualityComparer.Default.Equals(substituted, pointer.PointedAtType)
                ? type
                : new PointerTypeSymbolImplementation(substituted);
        }

        if (type is FunctionReturnTypeSymbolImplementation projection)
            return projection.Substitute(t => Substitute(t, substitutions));
        if (type is StructuralFunctionTypeSymbol function)
            return function.Substitute(t => Substitute(t, substitutions));

        if (type is StructuralUnionTypeSymbol union)
            return TypeSubstitution.SubstituteStructuralUnion(union, t => Substitute(t, substitutions));
        if (type is IntersectionTypeSymbol intersection)
            return TypeSubstitution.SubstituteIntersection(intersection, t => Substitute(t, substitutions));

        if (type is TupleTypeSymbol tupleType)
        {
            return TypeSubstitution.SubstituteTupleElements(
                tupleType,
                element => Substitute(element, substitutions));
        }

        if (type is NamedTypeSymbol namedType)
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(namedType);
            if (typeArguments.IsDefaultOrEmpty)
                return type;

            TypeSymbol[]? rewritten = null;
            for (var i = 0; i < typeArguments.Length; i++)
            {
                var original = typeArguments[i];
                var updated = Substitute(original, substitutions);
                if (SymbolEqualityComparer.Default.Equals(original, updated))
                    continue;

                rewritten ??= typeArguments.ToArray();
                rewritten[i] = updated;
            }

            if (rewritten is not null)
                return TypeSubstitution.GetDefinitionForSubstitution(namedType).Construct(rewritten);
        }

        return type;
    }
}
