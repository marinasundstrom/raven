using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DeconstructPatternServices
{
    TypeSymbol DeconstructPatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    TypeSymbol DeconstructPatternServices.AccessibleType(TypeSymbol type, Location location)
        => EnsureTypeAccessible(type, location);

    BoundPattern DeconstructPatternServices.BindElement(PositionalPatternElementSyntax element,
        TypeSymbol? type, SyntaxKind? keyword, bool bindDesignation)
    {
        if (keyword is { } binding)
            return BindPatternForAssignment(element.Pattern, type ?? Compilation.ErrorTypeSymbol, element.Pattern, binding);

        var pattern = BindPositionalPatternElement(element.Pattern, type);
        return bindDesignation ? BindPositionalPatternElementDesignation(element, pattern) : pattern;
    }

    BoundDesignator? DeconstructPatternServices.BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        => BindWholePatternDesignation(syntax, type);
}
