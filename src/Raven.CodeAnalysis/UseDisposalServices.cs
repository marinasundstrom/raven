namespace Raven.CodeAnalysis;

// Type lookup and runtime selection; disposal matching remains shared logic.
internal interface UseDisposalServices
{
    RuntimeDisposalContract? DisposalContract { get; }

    NamedTypeSymbol? GetDisposalType(string metadataName, string? assemblyName = null);

    NamedTypeSymbol GetSpecialType(SpecialType specialType);
}
