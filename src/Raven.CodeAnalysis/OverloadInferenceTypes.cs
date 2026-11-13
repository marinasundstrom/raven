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
        TypeSymbol type,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        switch (type)
        {
            case TypeParameterSymbol typeParameter:
                if (substitutions.TryGetValue(typeParameter, out var substitutedType))
                    return substitutedType;

                return type;

            case NullableTypeSymbol nullable:
                {
                    var underlyingType = SubstituteType(nullable.UnderlyingType, substitutions);
                    return SymbolEqualityComparer.Default.Equals(underlyingType, nullable.UnderlyingType)
                        ? type
                        : underlyingType.ApplySubstitutedNullability(nullable);
                }

            case ArrayTypeSymbol array:
                {
                    var elementType = SubstituteType(array.ElementType, substitutions);
                    return SymbolEqualityComparer.Default.Equals(elementType, array.ElementType)
                        ? type
                        : new ArrayTypeSymbolImplementation(array.BaseType, elementType, array.ContainingSymbol, array.ContainingType, array.ContainingNamespace, [], array.Rank, array.FixedLength);
                }

            case FunctionReturnTypeSymbolImplementation projection:
                return projection.Substitute(t => SubstituteType(t, substitutions));

            case StructuralFunctionSubstitution function:
                return function.Substitute(t => SubstituteType(t, substitutions));

            case TupleTypeSymbol tuple:
                return TypeSubstitution.SubstituteTupleElements(
                    tuple,
                    element => SubstituteType(element, substitutions));

            case NamedTypeSymbol named:
                {
                    var typeArguments = TypeSubstitution.GetShallowTypeArguments(named);
                    if (typeArguments.IsDefaultOrEmpty)
                        return type;

                    var rewritten = new TypeSymbol[typeArguments.Length];
                    var changed = false;

                    for (int i = 0; i < typeArguments.Length; i++)
                    {
                        var substitutedArg = SubstituteConstraintType(typeArguments[i], substitutions);
                        rewritten[i] = substitutedArg;
                        changed |= !ReferenceEquals(substitutedArg, typeArguments[i]);
                    }

                    if (!changed)
                        return type;

                    try
                    {
                        var definition = TypeSubstitution.GetDefinitionForSubstitution(named);
                        if (definition.Arity == rewritten.Length)
                            return definition.Construct(rewritten);
                    }
                    catch
                    {
                        // Keep the original constraint type if reconstruction fails.
                    }

                    return type;
                }
        }

        return type;
    }

    internal static TypeSymbol SubstituteType(
        TypeSymbol type,
        IReadOnlyDictionary<TypeParameterSymbol, TypeSymbol> substitutions)
    {
        switch (type)
        {
            case TypeParameterSymbol typeParameter:
                if (substitutions.TryGetValue(typeParameter, out var substitutedType) ||
                    TypeSubstitution.TryGetEquivalentTypeParameterSubstitution(typeParameter, substitutions, out substitutedType))
                {
                    return substitutedType;
                }

                return type;

            case NullableTypeSymbol nullable:
                {
                    var underlyingType = SubstituteType(nullable.UnderlyingType, substitutions);
                    return SymbolEqualityComparer.Default.Equals(underlyingType, nullable.UnderlyingType)
                        ? type
                        : underlyingType.ApplySubstitutedNullability(nullable);
                }

            case ArrayTypeSymbol array:
                {
                    var elementType = SubstituteType(array.ElementType, substitutions);
                    return SymbolEqualityComparer.Default.Equals(elementType, array.ElementType)
                        ? type
                        : new ArrayTypeSymbolImplementation(array.BaseType, elementType, array.ContainingSymbol, array.ContainingType, array.ContainingNamespace, [], array.Rank, array.FixedLength);
                }

            case FunctionReturnTypeSymbolImplementation projection:
                return projection.Substitute(t => SubstituteType(t, substitutions));

            case StructuralFunctionSubstitution function:
                return function.Substitute(t => SubstituteType(t, substitutions));

            case NamedTypeSymbol named:
                {
                    var typeArguments = TypeSubstitution.GetShallowTypeArguments(named);
                    if (typeArguments.IsDefaultOrEmpty)
                        return type;

                    var rewritten = new TypeSymbol[typeArguments.Length];
                    var changed = false;

                    for (var i = 0; i < typeArguments.Length; i++)
                    {
                        var substitutedArgument = SubstituteType(typeArguments[i], substitutions);
                        rewritten[i] = substitutedArgument;
                        changed |= !SymbolEqualityComparer.Default.Equals(substitutedArgument, typeArguments[i]);
                    }

                    if (!changed)
                        return type;

                    var definition = TypeSubstitution.GetDefinitionForSubstitution(named);
                    return definition.Arity == rewritten.Length
                        ? definition.Construct(rewritten)
                        : type;
                }

            default:
                return type;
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
