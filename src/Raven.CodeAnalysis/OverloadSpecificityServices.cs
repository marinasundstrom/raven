namespace Raven.CodeAnalysis;

internal interface OverloadSpecificityServices : TypeInferenceServices
{
    bool IsInterpolationCapture(TypeSymbol? type);
    bool HasExtensionReceiver(MethodSymbol method);

    bool UsesInhabitedDelegateResults { get; }

    Conversion ClassifyStandardExpressionConversion(BoundExpression expression, TypeSymbol destination);

    void ThrowIfCancellationRequested();
}
