using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class OverloadInferenceTypes
{
    internal static TypeSymbol NormalizeType(TypeSymbol type)
    {
        return type switch
        {
            LiteralTypeSymbol literal => literal.UnderlyingType,
            AddressTypeSymbol addressType => NormalizeType(addressType.ReferencedType),
            RefTypeSymbol refType => NormalizeType(refType.ElementType),
            _ => type,
        };
    }

    internal static TypeSymbol GetByRefInferenceElementType(TypeSymbol type)
        => type switch
        {
            AddressTypeSymbol addressType => addressType.ReferencedType,
            RefTypeSymbol refType => refType.ElementType,
            _ => type,
        };

    internal static bool TryGetTupleInferenceElementTypes(
        TypeSymbol type,
        out ImmutableArray<TypeSymbol> elementTypes)
    {
        if (type is TupleTypeSymbol tuple)
        {
            elementTypes = tuple.TupleElements.Select(static element => element.Type).ToImmutableArray();
            return true;
        }

        if (type is NamedTypeSymbol named &&
            (named.ConstructedFrom ?? named).SpecialType is >= SpecialType.System_ValueTuple_T1 and <= SpecialType.System_ValueTuple_TRest)
        {
            elementTypes = TypeSubstitution.GetShallowTypeArguments(named);
            return !elementTypes.IsDefaultOrEmpty;
        }

        elementTypes = default;
        return false;
    }

    internal static bool TryGetNullableInferenceUnderlyingType(
        TypeSymbol type,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? underlyingType)
    {
        if (type is NullableTypeSymbol nullable)
        {
            underlyingType = nullable.UnderlyingType;
            return true;
        }

        if (type is NamedTypeSymbol named &&
            (named.ConstructedFrom ?? named).SpecialType == SpecialType.System_Nullable_T)
        {
            var arguments = TypeSubstitution.GetShallowTypeArguments(named);
            if (arguments.Length == 1)
            {
                underlyingType = arguments[0];
                return true;
            }
        }

        underlyingType = null;
        return false;
    }

    internal static TypeParameterSymbol GetCanonicalTypeParameter(TypeParameterSymbol typeParameter, MethodSymbol? inferenceMethod)
    {
        if (inferenceMethod is null)
            return typeParameter;

        if (typeParameter.ContainingSymbol is MethodSymbol &&
            typeParameter.Ordinal >= 0 &&
            typeParameter.Ordinal < inferenceMethod.TypeParameters.Length)
        {
            return inferenceMethod.TypeParameters[typeParameter.Ordinal];
        }

        return typeParameter;
    }

    internal static TypeSymbol SubstituteConstraintType(
        TypeSymbol type, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
        => new Substitution(substitutions, constraint: true).Rewrite(type);

    internal static TypeSymbol SubstituteType(
        TypeSymbol type, IReadOnlyDictionary<TypeParameterSymbol, TypeSymbol> substitutions)
        => new Substitution(substitutions, constraint: false).Rewrite(type);

    private readonly struct Substitution(IReadOnlyDictionary<TypeParameterSymbol, TypeSymbol> substitutions, bool constraint)
    {
        internal TypeSymbol Rewrite(TypeSymbol type)
        {
            switch (type)
            {
                case TypeParameterSymbol parameter:
                    if (substitutions.TryGetValue(parameter, out var replacement) ||
                        (!constraint && TypeSubstitution.TryGetEquivalentTypeParameterSubstitution(parameter, substitutions, out replacement)))
                        return replacement;
                    return type;
                case NullableTypeSymbol nullable:
                    var underlying = Rewrite(nullable.UnderlyingType);
                    return SymbolEqualityComparer.Default.Equals(underlying, nullable.UnderlyingType)
                        ? type
                        : underlying.ApplySubstitutedNullability(nullable);
                case ArrayTypeSymbol array:
                    var element = Rewrite(array.ElementType);
                    return SymbolEqualityComparer.Default.Equals(element, array.ElementType)
                        ? type
                        : new ArrayTypeSymbolImplementation(array.BaseType, element, array.ContainingSymbol,
                            array.ContainingType, array.ContainingNamespace, [], array.Rank, array.FixedLength);
                case FunctionReturnTypeSymbolImplementation projection:
                    return projection.Substitute(Rewrite);
                case StructuralFunctionSubstitution function:
                    return function.Substitute(Rewrite);
                case StructuralUnionTypeSymbol union:
                    return TypeSubstitution.SubstituteStructuralUnion(union, Rewrite);
                case IntersectionTypeSymbol intersection:
                    return TypeSubstitution.SubstituteIntersection(intersection, Rewrite);
                case TupleTypeSymbol tuple:
                    return TypeSubstitution.SubstituteTupleElements(tuple, Rewrite);
                case NamedTypeSymbol named:
                    return RewriteNamedType(named);
                default:
                    return type;
            }
        }

        private TypeSymbol RewriteNamedType(NamedTypeSymbol named)
        {
            var arguments = TypeSubstitution.GetShallowTypeArguments(named);
            if (arguments.IsDefaultOrEmpty)
                return named;

            TypeSymbol[]? rewritten = null;
            for (var i = 0; i < arguments.Length; i++)
            {
                var original = arguments[i];
                var replacement = Rewrite(original);
                if (constraint ? ReferenceEquals(original, replacement) : SymbolEqualityComparer.Default.Equals(original, replacement))
                    continue;

                rewritten ??= arguments.ToArray();
                rewritten[i] = replacement;
            }

            if (rewritten is null)
                return named;

            try
            {
                var definition = TypeSubstitution.GetDefinitionForSubstitution(named);
                return definition.Arity == rewritten.Length ? definition.Construct(rewritten) : named;
            }
            catch (Exception ex) when (constraint && ex is not OperationCanceledException)
            {
                // Constraint checking can continue with the original bound.
                return named;
            }
        }
    }

    internal static bool TryGetInferredTypeArgument(
        TypeParameterSymbol typeParameter,
        IReadOnlyDictionary<TypeParameterSymbol, TypeSymbol> substitutions,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? inferredType)
    {
        if (substitutions.TryGetValue(typeParameter, out inferredType))
            return true;

        foreach (var entry in substitutions)
        {
            if (!AreEquivalentTypeParameters(typeParameter, entry.Key))
                continue;

            inferredType = entry.Value;
            return true;
        }

        inferredType = null;
        return false;
    }

    internal static bool AreEquivalentTypeParameters(
        TypeParameterSymbol left,
        TypeParameterSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left.OwnerKind != right.OwnerKind ||
            left.Ordinal != right.Ordinal)
        {
            return false;
        }

        return HaveEquivalentTypeParameterOwners(left.ContainingSymbol, right.ContainingSymbol);
    }

    internal static bool HaveEquivalentTypeParameterOwners(
        Symbol? leftOwner,
        Symbol? rightOwner)
    {
        if (leftOwner is null || rightOwner is null)
            return false;

        if (SymbolEqualityComparer.Default.Equals(leftOwner, rightOwner))
            return true;

        if (leftOwner is NamedTypeSymbol leftType &&
            rightOwner is NamedTypeSymbol rightType)
        {
            return SymbolEqualityComparer.Default.Equals(
                TypeSubstitution.GetDefinitionForSubstitution(leftType),
                TypeSubstitution.GetDefinitionForSubstitution(rightType));
        }

        if (leftOwner is MethodSymbol leftMethod &&
            rightOwner is MethodSymbol rightMethod)
        {
            return SymbolEqualityComparer.Default.Equals(
                leftMethod.OriginalDefinition ?? leftMethod,
                rightMethod.OriginalDefinition ?? rightMethod);
        }

        return false;
    }
}
