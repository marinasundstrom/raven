using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class TypeInferenceMatcher
{
    internal static bool TryInferFromTypes(
        TypeInferenceMatchingServices compilation,
        TypeSymbol parameterTypeInput,
        TypeSymbol argumentTypeInput,
        TypeInferenceBounds substitutions,
        MethodSymbol? inferenceMethod,
        TypeInferenceBounds.BoundKind boundKind = TypeInferenceBounds.BoundKind.Lower,
        bool allowIdentityInference = false)
    {
        var parameterType = OverloadInferenceTypes.NormalizeType(parameterTypeInput);
        var argumentType = OverloadInferenceTypes.NormalizeType(argumentTypeInput);

        if (argumentType.TypeKind == TypeKind.Error)
            return false;

        if (OverloadInferenceTypes.TryGetNullableInferenceUnderlyingType(parameterType, out var nullableParameterType))
        {
            // An unconstrained T? is an annotation on T. A nullable value
            // argument therefore contributes Nullable<V>, not V, as its bound.
            var preserveNullableValueArgument = parameterType.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType &&
                argumentType.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType;
            var nullableArgumentType = !preserveNullableValueArgument &&
                OverloadInferenceTypes.TryGetNullableInferenceUnderlyingType(argumentType, out var underlyingArgumentType)
                ? underlyingArgumentType
                : argumentType;

            return TryInferFromTypes(
                compilation,
                nullableParameterType,
                nullableArgumentType,
                substitutions,
                inferenceMethod, boundKind, allowIdentityInference);
        }

        if (OverloadInferenceTypes.TryGetTupleInferenceElementTypes(parameterType, out var parameterTupleElements) &&
            OverloadInferenceTypes.TryGetTupleInferenceElementTypes(argumentType, out var argumentTupleElements))
        {
            if (parameterTupleElements.Length != argumentTupleElements.Length)
                return false;

            for (var i = 0; i < parameterTupleElements.Length; i++)
            {
                if (!TryInferFromTypes(
                        compilation,
                        parameterTupleElements[i],
                        argumentTupleElements[i],
                        substitutions,
                        inferenceMethod, boundKind, allowIdentityInference))
                {
                    return false;
                }
            }

            return true;
        }

        if (parameterType is TypeParameterSymbol typeParameter)
        {
            typeParameter = OverloadInferenceTypes.GetCanonicalTypeParameter(typeParameter, inferenceMethod);
            argumentType = OverloadInferenceTypes.NormalizeType(argumentType);

            // Contextual callback hints can still contain this method's own
            // parameter. Such a placeholder supplies no new inference evidence.
            // Ordinary arguments do: a recursive call may infer the enclosing T.
            if (!allowIdentityInference && argumentType is TypeParameterSymbol argumentParameter &&
                OverloadInferenceTypes.AreEquivalentTypeParameters(typeParameter, argumentParameter))
            {
                return true;
            }

            // A null literal does not provide a concrete type for type-parameter inference.
            // Keep existing substitutions (if any), but do not infer a new substitution from null.
            if (argumentType.TypeKind == TypeKind.Null)
                return true;

            substitutions.AddBound(compilation, typeParameter, argumentType, boundKind);
            return true;
        }

        if (parameterType is IStructuralFunctionIdentity parameterFunction && argumentType is IStructuralFunctionIdentity argumentFunction)
        {
            if (!parameterFunction.ParameterRefKinds.SequenceEqual(argumentFunction.ParameterRefKinds)) return false;
            for (var i = 0; i < parameterFunction.ParameterTypes.Length; i++)
                if (!TryInferFromTypes(compilation, parameterFunction.ParameterTypes[i], argumentFunction.ParameterTypes[i], substitutions, inferenceMethod, TypeInferenceBounds.Reverse(boundKind), allowIdentityInference)) return false;
            return TryInferFromTypes(compilation, parameterFunction.ReturnType, argumentFunction.ReturnType, substitutions, inferenceMethod, boundKind, allowIdentityInference);
        }

        if (parameterType is NamedTypeSymbol paramNamed)
        {
            if (TryGetSpanTypeInfo(paramNamed, out var parameterElementType, out var parameterIsReadOnly) &&
                TryGetSpanInferenceElementType(argumentType, parameterIsReadOnly, out var argumentElementType))
            {
                return TryInferFromTypes(
                    compilation,
                    parameterElementType,
                    argumentElementType,
                    substitutions,
                    inferenceMethod, boundKind, allowIdentityInference);
            }

            if (argumentType is NamedTypeSymbol argNamed)
            {
                if (TryUnifyNamedType(paramNamed, argNamed))
                    return true;

                foreach (var iface in argNamed.AllInterfaces)
                {
                    if (TryUnifyNamedType(paramNamed, iface))
                        return true;
                }

                for (var baseType = argNamed.BaseType; baseType is not null; baseType = baseType.BaseType)
                {
                    if (TryUnifyNamedType(paramNamed, baseType))
                        return true;
                }
            }
            else if (argumentType is ArrayTypeSymbol arrayArgument)
            {
                var parameterArguments = TypeSubstitution.GetShallowTypeArguments(paramNamed);
                if ((paramNamed.ConstructedFrom ?? paramNamed).SpecialType is SpecialType.System_Collections_Generic_IEnumerable_T or
                    SpecialType.System_Collections_Generic_ICollection_T or
                    SpecialType.System_Collections_Generic_IList_T ||
                    IsGenericCollectionInterface(paramNamed, "IReadOnlyCollection") ||
                    IsGenericCollectionInterface(paramNamed, "IReadOnlyList"))
                {
                    return !parameterArguments.IsDefaultOrEmpty &&
                        TryInferFromTypes(compilation, parameterArguments[0], arrayArgument.ElementType, substitutions, inferenceMethod, boundKind, allowIdentityInference);
                }

                foreach (var iface in arrayArgument.AllInterfaces)
                {
                    if (TryUnifyNamedType(paramNamed, iface))
                        return true;
                }
            }
        }

        if (parameterType is ArrayTypeSymbol paramArray && argumentType is ArrayTypeSymbol argArray)
            return TryInferFromTypes(compilation, paramArray.ElementType, argArray.ElementType, substitutions, inferenceMethod, boundKind, allowIdentityInference);

        return true;

        bool TryGetSpanInferenceElementType(
            TypeSymbol type,
            bool allowReadOnlySpan,
            [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? elementType)
        {
            if (type is ArrayTypeSymbol { IsSZArray: true } array)
            {
                elementType = array.ElementType;
                return true;
            }

            if (type.SpecialType == SpecialType.System_String && allowReadOnlySpan)
            {
                elementType = compilation.GetSpecialType(SpecialType.System_Char);
                return true;
            }

            if (type is NamedTypeSymbol named &&
                TryGetSpanTypeInfo(named, out elementType, out var argumentIsReadOnly) &&
                (allowReadOnlySpan || !argumentIsReadOnly))
            {
                return true;
            }

            elementType = null;
            return false;
        }

        bool TryUnifyNamedType(NamedTypeSymbol parameterNamed, NamedTypeSymbol argumentNamed)
        {
            var parameterDefinition = TypeSubstitution.GetDefinitionForSubstitution(parameterNamed);
            var argumentDefinition = TypeSubstitution.GetDefinitionForSubstitution(argumentNamed);
            if (!SymbolEqualityComparer.Default.Equals(parameterDefinition, argumentDefinition))
                return false;

            var paramArguments = TypeSubstitution.GetShallowTypeArguments(parameterNamed);
            var argArguments = TypeSubstitution.GetShallowTypeArguments(argumentNamed);

            if (paramArguments.IsDefault)
                paramArguments = ImmutableArray<TypeSymbol>.Empty;

            if (argArguments.IsDefault)
                argArguments = ImmutableArray<TypeSymbol>.Empty;

            if (paramArguments.Length != argArguments.Length)
                return false;

            // A nested type can carry all its type arguments on its owner,
            // as in ImmutableArray<T>.Builder. Owner arguments are invariant.
            if (parameterNamed.ContainingType is { } parameterOwner &&
                argumentNamed.ContainingType is { } argumentOwner &&
                !TryInferFromTypes(compilation, parameterOwner, argumentOwner, substitutions,
                    inferenceMethod, TypeInferenceBounds.BoundKind.Exact, allowIdentityInference))
                return false;

            for (int i = 0; i < paramArguments.Length; i++)
            {
                var variance = parameterDefinition.TypeParameters[i].Variance;
                var argumentBound = boundKind == TypeInferenceBounds.BoundKind.Exact
                    ? boundKind
                    : variance switch
                    {
                        VarianceKind.Out => boundKind,
                        VarianceKind.In => TypeInferenceBounds.Reverse(boundKind),
                        _ => TypeInferenceBounds.BoundKind.Exact
                    };
                if (!TryInferFromTypes(compilation, paramArguments[i], argArguments[i], substitutions, inferenceMethod, argumentBound, allowIdentityInference))
                    return false;
            }

            return true;
        }
    }

    private static bool IsGenericCollectionInterface(NamedTypeSymbol parameterNamed, string interfaceName)
    {
        var definition = parameterNamed.ConstructedFrom ?? parameterNamed;

        if (!string.Equals(definition.Name, interfaceName, StringComparison.Ordinal))
            return false;

        return definition.ContainingType is null && definition.ContainingNamespace is
        {
            Name: "Generic",
            ContainingNamespace:
            {
                Name: "Collections",
                ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true }
            }
        };
    }

    internal static bool TryGetSpanTypeInfo(
        TypeSymbol type,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? elementType,
        out bool isReadOnly)
    {
        elementType = null;
        isReadOnly = false;

        if (type is not NamedTypeSymbol named ||
            named.TypeArguments.Length != 1 ||
            named.ContainingType is not null ||
            named.ContainingNamespace is not { Name: "System", ContainingNamespace.IsGlobalNamespace: true } ||
            named.Name is not ("Span" or "ReadOnlySpan"))
        {
            return false;
        }

        elementType = named.TypeArguments[0];
        isReadOnly = named.Name == "ReadOnlySpan";
        return true;
    }
}
