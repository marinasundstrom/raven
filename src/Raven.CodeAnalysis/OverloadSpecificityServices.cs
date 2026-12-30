namespace Raven.CodeAnalysis;

internal interface OverloadSpecificityServices : TypeInferenceServices
{
    bool PrefersInterpolationTarget(TypeSymbol left, TypeSymbol right);
    bool HasExtensionReceiver(MethodSymbol method);

    bool UsesInhabitedDelegateResults { get; }

    Conversion ClassifyStandardExpressionConversion(BoundExpression expression, TypeSymbol destination);

    void ThrowIfCancellationRequested();
}
