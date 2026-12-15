using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : ConversionClassifierServices, ExtensionConversionServices, UncachedConversionServices
{
    Conversion StandardConversionServices.ClassifyStandard(TypeSymbol source, TypeSymbol destination) =>
        ClassifyConversion(source, destination, includeUserDefined: false);

    private readonly ExtensionConversionLookup _extensionConversions = new();
    private readonly ConversionCache _conversionCache = new();

    public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined = true)
    {
        if (source is null || destination is null)
            return Conversion.None;

        return _conversionCache.Classify(this, source, destination, includeUserDefined,
            canCache: SourceDeclarationsComplete && !_extensionConversions.IsDiscovering);
    }

    Conversion UncachedConversionServices.ClassifyUncached(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
        ConversionClassifier.Classify(this, source, destination, includeUserDefined, isChecked: false);

    internal Conversion ClassifyCheckedConversion(TypeSymbol source, TypeSymbol destination)
        => source is null || destination is null
            ? Conversion.None
            : ConversionClassifier.Classify(this, source, destination, includeUserDefined: true, isChecked: true);

    bool ConversionClassifierServices.UseGraphemeChar => Options.UseGraphemeChar;
    bool ConversionClassifierServices.AllowArrayCovariance => Options.AllowArrayCovariance;
    bool ConversionClassifierServices.SupportsFunctionReturnTypeProjection => SupportsFunctionReturnTypeProjection;
    string? ConversionClassifierServices.ErasedValueCarrierMetadataName => _target.RuntimeContract.ErasedValueCarrierMetadataName;

    bool UserDefinedConversionServices.MatchesUnionCase(TypeSymbol source, TypeSymbol parameter) =>
        DiscriminatedUnionConversion.MatchesCase(source, parameter);

    IEnumerable<MethodSymbol> UserDefinedConversionServices.Extensions(TypeSymbol source, TypeSymbol destination) =>
        _extensionConversions.Candidates(this, source, destination, SourceDeclarationsComplete);

    IEnumerable<NamedTypeSymbol> ExtensionConversionServices.GetExtensionConversionContainers() =>
        SymbolLookup.GetExtensionConversionContainers();
}
