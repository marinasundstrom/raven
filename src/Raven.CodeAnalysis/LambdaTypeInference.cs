using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class LambdaTypeInference
{
    internal static bool TryInfer(
        CallbackInferenceServices compilation,
        MethodSymbol invoke,
        BoundFunctionExpression lambda,
        TypeInferenceBounds substitutions,
        MethodSymbol? inferenceMethod)
    {
        var lambdaParameters = lambda.Parameters.ToImmutableArray();
        if (invoke.Parameters.Length != lambdaParameters.Length)
            return false;

        for (int i = 0; i < invoke.Parameters.Length; i++)
        {
            var parameter = invoke.Parameters[i];
            var lambdaParameter = lambdaParameters[i];
            var lambdaParameterType = lambdaParameter.Type;

            if (lambdaParameterType is null || lambdaParameterType.TypeKind == TypeKind.Error)
                continue;

            if (lambdaParameterType is TypeParameterSymbol)
                continue;

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, parameter.Type, lambdaParameterType, substitutions, inferenceMethod, TypeInferenceBounds.BoundKind.Exact))
                return false;
        }

        var lambdaReturnType = lambda.ReturnType;
        TypeSymbol? collectedAsyncReturn = null;

        static bool ContainsTypeParameter(TypeSymbol type)
        {
            switch (type)
            {
                case TypeParameterSymbol:
                    return true;
                case ArrayTypeSymbol array:
                    return ContainsTypeParameter(array.ElementType);
                case RefTypeSymbol refType:
                    return ContainsTypeParameter(refType.ElementType);
                case NullableTypeSymbol nullable:
                    return ContainsTypeParameter(nullable.UnderlyingType);
                case FunctionReturnTypeSymbol projection:
                    return ContainsTypeParameter(projection.FunctionType);
                case StructuralFunctionTypeSymbol function:
                    return ContainsTypeParameter(function.ReturnType) || function.ParameterTypes.Any(ContainsTypeParameter);
                case TupleTypeSymbol tuple:
                    return tuple.TupleElements.Any(e => ContainsTypeParameter(e.Type));
                case NamedTypeSymbol named:
                    {
                        var typeArguments = TypeSubstitution.GetShallowTypeArguments(named);
                        return !typeArguments.IsDefaultOrEmpty && typeArguments.Any(ContainsTypeParameter);
                    }
                default:
                    return false;
            }
        }

        if (lambda.Symbol is LambdaSymbol { IsAsync: true })
        {
            collectedAsyncReturn = ReturnTypeCollector.InferAsync(compilation, lambda.Body);

            // Prefer the already computed async return over re-inferring from the raw body
            // so we keep task-shaped inference (including nullable/Task<Unit> normalization)
            // when replaying the lambda for generic inference.
            if (lambdaReturnType is { TypeKind: not TypeKind.Error })
            {
                lambdaReturnType = AsyncReturnTypeUtilities.InferAsyncReturnType(compilation, lambdaReturnType);
            }
            else
            {
                lambdaReturnType = AsyncReturnTypeUtilities.InferAsyncReturnType(compilation, lambda.Body);
            }

            // If the async return still contains type parameters (e.g., Task<T>), fall back to
            // inferring the async return directly from the body so overload resolution can learn
            // about concrete return values such as `int` from `return 42` in a block-bodied async
            // lambda.
            if (lambdaReturnType is { TypeKind: not TypeKind.Error } withTypeParams && ContainsTypeParameter(withTypeParams))
            {
                var inferredFromBody = collectedAsyncReturn ?? AsyncReturnTypeUtilities.InferAsyncReturnType(compilation, lambda.Body);
                if (inferredFromBody is { TypeKind: not TypeKind.Error })
                    lambdaReturnType = inferredFromBody;
            }
        }

        if ((lambdaReturnType is null || lambdaReturnType.TypeKind == TypeKind.Error) &&
            lambda.Body.Type is { TypeKind: not TypeKind.Error } bodyType)
        {
            lambdaReturnType = bodyType;
        }
        else if (lambdaReturnType is TypeParameterSymbol &&
                 lambda.Body.Type is { TypeKind: not TypeKind.Error } inferredBodyType)
        {
            lambdaReturnType = inferredBodyType;
        }

        if (collectedAsyncReturn is { TypeKind: not TypeKind.Error })
        {
            if (lambdaReturnType is null || lambdaReturnType.TypeKind == TypeKind.Error || ContainsTypeParameter(lambdaReturnType))
                lambdaReturnType = collectedAsyncReturn;
        }
        if (lambdaReturnType is not null && lambdaReturnType.TypeKind != TypeKind.Error)
        {
            if (lambda.Symbol is LambdaSymbol { IsAsync: true })
            {
                var lambdaResult = AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, lambdaReturnType)
                    ?? lambdaReturnType;
                var expectedResult = AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, invoke.ReturnType)
                    ?? invoke.ReturnType;

                if (lambdaResult is TypeParameterSymbol &&
                    collectedAsyncReturn is { TypeKind: not TypeKind.Error })
                {
                    var collectedAsyncResult = AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, collectedAsyncReturn)
                        ?? collectedAsyncReturn;

                    if (collectedAsyncResult is { TypeKind: not TypeKind.Error })
                        lambdaResult = collectedAsyncResult;
                }

                if (!TypeInferenceMatcher.TryInferFromTypes(compilation, expectedResult, lambdaResult, substitutions, inferenceMethod))
                    return false;
            }
            else
            {
                if (!TypeInferenceMatcher.TryInferFromTypes(compilation, invoke.ReturnType, lambdaReturnType, substitutions, inferenceMethod))
                    return false;
            }
        }

        return true;
    }
}
