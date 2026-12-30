namespace Raven.CodeAnalysis;

internal interface OverloadCandidateSelectionServices
{
    void ThrowIfCancellationRequested();

    int GetPriority(MethodSymbol method);

    string GetLookupIdentity(MethodSymbol method);

    string? GetDeclaringTypeIdentity(MethodSymbol method);

    bool IsMoreSpecific(MethodSymbol candidate, MethodSymbol current);
}
