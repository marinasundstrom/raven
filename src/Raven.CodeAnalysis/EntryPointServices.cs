namespace Raven.CodeAnalysis;

internal interface EntryPointServices
{
    bool UsesTargetEntryPoint { get; }

    NamedTypeSymbol GetSpecialType(SpecialType specialType);

    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);

    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank = 1, int? fixedLength = null);
}
