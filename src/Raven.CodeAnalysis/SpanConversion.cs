using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class SpanConversion
{
    internal static Conversion Classify(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        if (destination is not NamedTypeSymbol { Name: "ReadOnlySpan" } target ||
            Element(target) is not { } to || SourceElement(source) is not { } from ||
            SymbolEqualityComparer.Default.Equals(from, to) ||
            !StandardConversion.SupportsVariance(from) || !StandardConversion.SupportsVariance(to))
            return Conversion.None;

        var element = host.ClassifyStandard(from, to);
        if (!element.IsImplicit || !element.IsReference)
            return Conversion.None;

        foreach (var member in target.GetMembers("CastUp"))
        {
            if (member is MethodSymbol { IsStatic: true, Arity: 1, Parameters.Length: 1 } method)
                return new Conversion(isImplicit: true, isUserDefined: true, methodSymbol: method.Construct(from));
        }

        return Conversion.None;
    }

    private static TypeSymbol? SourceElement(TypeSymbol type) => type switch
    {
        ArrayTypeSymbol { IsSZArray: true } array => array.ElementType,
        NamedTypeSymbol span => Element(span),
        _ => null
    };

    private static TypeSymbol? Element(NamedTypeSymbol span) =>
        TypeInferenceMatcher.TryGetSpanTypeInfo(span, out var element, out _) ? element : null;
}
