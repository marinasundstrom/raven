namespace Raven.CodeAnalysis;

internal interface MethodGroupCompatibilityServices : TypeInferenceServices
{
    MethodSymbol? ConstructCandidate(MethodSymbol candidate, MethodSymbol delegateInvoke);

    void ThrowIfCancellationRequested();
}
