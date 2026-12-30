using System.Collections.Generic;
using System.Threading;

namespace Raven.CodeAnalysis;

internal interface CompilationConversionServices
{
    bool SourceDeclarationsComplete { get; }
    bool UseGraphemeChar { get; }
    bool AllowArrayCovariance { get; }
    bool SupportsFunctionReturnTypeProjection { get; }
    string? ErasedValueCarrierMetadataName { get; }
    NamedTypeSymbol GetSpecialType(SpecialType specialType);
    IEnumerable<NamedTypeSymbol> GetExtensionConversionContainers();
}

public partial class Compilation : CompilationConversionServices
{
    private CompilationConversions? _conversions;

    public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined = true) =>
        CompilationConversions.GetOrCreate(ref _conversions, this).ClassifyConversion(source, destination, includeUserDefined);

    internal Conversion ClassifyCheckedConversion(TypeSymbol source, TypeSymbol destination) =>
        CompilationConversions.GetOrCreate(ref _conversions, this).ClassifyCheckedConversion(source, destination);

    bool CompilationConversionServices.SourceDeclarationsComplete => SourceDeclarationsComplete;
    bool CompilationConversionServices.UseGraphemeChar => Options.UseGraphemeChar;
    bool CompilationConversionServices.AllowArrayCovariance => Options.AllowArrayCovariance;
    bool CompilationConversionServices.SupportsFunctionReturnTypeProjection => SupportsFunctionReturnTypeProjection;
    string? CompilationConversionServices.ErasedValueCarrierMetadataName => _target.RuntimeContract.ErasedValueCarrierMetadataName;

    IEnumerable<NamedTypeSymbol> CompilationConversionServices.GetExtensionConversionContainers() =>
        SymbolLookup.GetExtensionConversionContainers();
}

internal sealed class CompilationConversions(CompilationConversionServices services) :
    ConversionClassifierServices, ExtensionConversionServices, UncachedConversionServices
{
    private readonly ExtensionConversionLookup _extensionConversions = new();
    private readonly ConversionCache _conversionCache = new();

    internal static CompilationConversions GetOrCreate(ref CompilationConversions? slot, CompilationConversionServices services)
    {
        if (Volatile.Read(ref slot) is { } current)
            return current;

        var created = new CompilationConversions(services);
        return Interlocked.CompareExchange(ref slot, created, null) ?? created;
    }

    public Conversion ClassifyConversion(TypeSymbol? source, TypeSymbol? destination, bool includeUserDefined = true)
    {
        if (source is null || destination is null)
            return Conversion.None;

        return _conversionCache.Classify(this, source, destination, includeUserDefined,
            canCache: services.SourceDeclarationsComplete && !_extensionConversions.IsDiscovering);
    }

    internal Conversion ClassifyCheckedConversion(TypeSymbol? source, TypeSymbol? destination) =>
        source is null || destination is null
            ? Conversion.None
            : ConversionClassifier.Classify(this, source, destination, includeUserDefined: true, isChecked: true);

    Conversion StandardConversionServices.ClassifyStandard(TypeSymbol source, TypeSymbol destination) =>
        ClassifyConversion(source, destination, includeUserDefined: false);

    Conversion UncachedConversionServices.ClassifyUncached(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
        ConversionClassifier.Classify(this, source, destination, includeUserDefined, isChecked: false);

    bool ConversionClassifierServices.UseGraphemeChar => services.UseGraphemeChar;
    bool ConversionClassifierServices.AllowArrayCovariance => services.AllowArrayCovariance;
    bool ConversionClassifierServices.SupportsFunctionReturnTypeProjection => services.SupportsFunctionReturnTypeProjection;
    string? ConversionClassifierServices.ErasedValueCarrierMetadataName => services.ErasedValueCarrierMetadataName;
    NamedTypeSymbol ConversionClassifierServices.GetSpecialType(SpecialType specialType) => services.GetSpecialType(specialType);

    bool UserDefinedConversionServices.MatchesUnionCase(TypeSymbol source, TypeSymbol parameter) =>
        DiscriminatedUnionConversion.MatchesCase(source, parameter);

    IEnumerable<MethodSymbol> UserDefinedConversionServices.Extensions(TypeSymbol source, TypeSymbol destination) =>
        _extensionConversions.Candidates(this, source, destination, services.SourceDeclarationsComplete);

    IEnumerable<NamedTypeSymbol> ExtensionConversionServices.GetExtensionConversionContainers() =>
        services.GetExtensionConversionContainers();
}
