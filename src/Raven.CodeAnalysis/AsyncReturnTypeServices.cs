namespace Raven.CodeAnalysis;

internal interface AsyncReturnTypeServices
{
    RuntimeIterationContract? RuntimeIterationContract { get; }
    TypeSymbol ErrorTypeSymbol { get; }
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);
}
