namespace Raven.CodeAnalysis;

internal interface ArgumentEvaluationServices : MethodGroupCompatibilityServices
{
    CallbackInferenceServices AsyncCallbacks { get; }

    FunctionExpressionServices FunctionExpressions { get; }

    bool IsUninhabitedVoid(TypeSymbol type);

    Conversion ClassifyExpressionConversion(BoundExpression expression, TypeSymbol destination);

    void ReportComparison(ParameterSymbol parameter, TypeSymbol? argumentType, OverloadArgumentComparisonResult result, string? detail);
}
