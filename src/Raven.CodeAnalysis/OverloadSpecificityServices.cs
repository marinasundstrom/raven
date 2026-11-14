namespace Raven.CodeAnalysis;

internal interface OverloadSpecificityServices : TypeInferenceServices
{
    bool HasExtensionReceiver(MethodSymbol method);

    bool UsesInhabitedDelegateResults { get; }

    Conversion ClassifyStandardExpressionConversion(BoundExpression expression, TypeSymbol destination);

    void ThrowIfCancellationRequested();
}
