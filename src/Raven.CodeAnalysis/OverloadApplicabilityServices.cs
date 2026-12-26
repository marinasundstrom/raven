namespace Raven.CodeAnalysis;

internal interface OverloadApplicabilityServices : TypeInferenceServices
{
    bool IsInterpolationCapture(TypeSymbol? type, RefKind refKind);
    void ThrowIfCancellationRequested();

    bool TryEvaluateArgument(ParameterSymbol parameter, BoundExpression argument, RefKind argumentRefKind, ref int score);

    bool TryEvaluateParamsElement(ParameterSymbol parameter, BoundExpression argument, ref int score);

    void ReportComparison(ParameterSymbol parameter, TypeSymbol? argumentType, OverloadArgumentComparisonResult result, string? detail);
}
