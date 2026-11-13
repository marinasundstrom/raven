namespace Raven.CodeAnalysis;

// Conversion policy belongs to Compilation; bounds belong to one candidate.
internal interface TypeInferenceServices
{
    Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined);
}

internal interface TypeInferenceMatchingServices : TypeInferenceServices
{
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
}
