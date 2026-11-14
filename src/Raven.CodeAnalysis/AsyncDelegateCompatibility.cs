using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class AsyncDelegateCompatibility
{
    internal static bool IsCompatible(
        BoundFunctionExpression lambda,
        TypeSymbol delegateReturnTypeInput,
        CallbackInferenceServices compilation,
        out string? failureDetail)
    {
        failureDetail = null;
        AsyncReturnTypeServices asyncServices = compilation;
        var lambdaAsyncReturn = AsyncReturnTypeUtilities.InferAsyncReturnType(compilation, lambda.Body);
        var lambdaAsyncResult = AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, lambdaAsyncReturn)
            ?? lambdaAsyncReturn;

        var delegateReturnType = delegateReturnTypeInput.GetNonNullableType();

        if (delegateReturnType.SpecialType == SpecialType.System_Void)
        {
            var unitType = asyncServices.GetSpecialType(SpecialType.System_Unit);
            var compatible = SymbolEqualityComparer.Default.Equals(lambdaAsyncResult, unitType);
            if (!compatible)
                failureDetail = $"async lambda result {lambdaAsyncResult?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)} does not map to void";

            return compatible;
        }

        var unit = asyncServices.GetSpecialType(SpecialType.System_Unit);

        if (AsyncReturnTypeUtilities.IsNonGenericTaskLike(delegateReturnType))
        {
            var compatible = SymbolEqualityComparer.Default.Equals(lambdaAsyncResult, unit);
            if (!compatible)
                failureDetail = $"async lambda result {lambdaAsyncResult?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)} does not map to {delegateReturnType.Name}";

            return compatible;
        }

        if (AsyncReturnTypeUtilities.ExtractAsyncResultType(asyncServices, delegateReturnType) is { } expectedResult)
        {
            var conversion = compilation.ClassifyConversion(lambdaAsyncResult, expectedResult, includeUserDefined: true);
            if (conversion.Exists && conversion.IsImplicit)
                return true;

            failureDetail = $"async lambda result {lambdaAsyncResult?.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)} does not map to {expectedResult.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)}";
            return false;
        }

        failureDetail = $"delegate return {delegateReturnType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat)} is not task-shaped";
        return false;
    }
}
