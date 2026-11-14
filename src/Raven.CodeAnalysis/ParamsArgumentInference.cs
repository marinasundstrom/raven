using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal static class ParamsArgumentInference
{
    internal static bool TryInfer(
        ParamsInferenceServices compilation,
        ParameterSymbol paramsParameter,
        IReadOnlyList<BoundArgument> paramsArguments,
        TypeInferenceBounds substitutions,
        MethodSymbol inferenceMethod)
    {
        if (paramsArguments.Count == 0)
            return true;

        if (paramsArguments.Count == 1 &&
            !paramsArguments[0].IsSpread &&
            paramsArguments[0].Type is TypeSymbol singleParamsType)
        {
            // Collection expressions have a provisional natural type; their
            // elements participate in target-typed collection inference instead
            // of requiring a conversion from that provisional collection object.
            if (paramsArguments[0].Expression is BoundCollectionExpression &&
                ParameterCollectionTypes.TryGetElementType(paramsParameter.Type, out var parameterElementType) &&
                ParameterCollectionTypes.TryGetElementType(singleParamsType, out var argumentElementType))
            {
                return TypeInferenceMatcher.TryInferFromTypes(compilation, parameterElementType, argumentElementType,
                    substitutions, inferenceMethod, allowIdentityInference: true);
            }

            // Try normal form speculatively. A successful inference walk can
            // contribute no bounds (for example T[] against int), so it is not
            // enough to establish normal-form applicability. Keep those bounds
            // only when the inferred collection actually accepts the argument.
            var normalFormBounds = new TypeInferenceBounds();
            normalFormBounds.PreserveExistingFrom(substitutions);
            if (TypeInferenceMatcher.TryInferFromTypes(compilation, paramsParameter.Type, singleParamsType,
                    normalFormBounds, inferenceMethod, allowIdentityInference: true) &&
                compilation.ClassifyExpressionConversion(paramsArguments[0].Expression,
                    OverloadInferenceTypes.SubstituteType(paramsParameter.Type, normalFormBounds)).IsImplicit)
            {
                substitutions.ReplaceWith(normalFormBounds);
                return true;
            }
        }

        if (!ParameterCollectionTypes.TryGetElementType(paramsParameter.Type, out var elementType))
            return true;

        foreach (var paramsArgument in paramsArguments)
        {
            var argumentType = paramsArgument.Type;
            if (argumentType is null || argumentType.TypeKind == TypeKind.Error)
                continue;

            if (paramsArgument.IsSpread)
            {
                if (!ParameterCollectionTypes.TryGetElementType(argumentType, out var spreadElementType))
                    continue;

                if (!TypeInferenceMatcher.TryInferFromTypes(compilation, elementType, spreadElementType, substitutions, inferenceMethod, allowIdentityInference: true))
                    return false;

                continue;
            }

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, elementType, argumentType, substitutions, inferenceMethod, allowIdentityInference: true))
                return false;
        }

        return true;
    }
}
