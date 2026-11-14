namespace Raven.CodeAnalysis;

internal interface ParamsInferenceServices : TypeInferenceMatchingServices
{
    Conversion ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination);
}
