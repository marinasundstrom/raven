using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PositionalPatternServices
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

    MethodSymbol? PositionalPatternServices.FindMethod(TypeSymbol input, int count)
        => FindDeconstructMethod(input, count);

    ImmutableArray<TypeSymbol> PositionalPatternServices.GetElementTypes(TypeSymbol input)
    {
        var types = GetTupleElementTypes(input);
        return types.IsDefaultOrEmpty ? GetPrimaryConstructorDeconstructionElementTypes(input) : types;
    }

    TypeSymbol PositionalPatternServices.CreateTuple((string? name, TypeSymbol type)[] elements)
        => Compilation.CreateTupleTypeSymbol(elements);

    string PositionalPatternServices.DisplayType(TypeSymbol input) => GetPatternTypeDisplay(input);

    BoundPattern PositionalPatternServices.BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        => BindPattern(syntax, expected);

    BoundPattern PositionalPatternServices.BindVariable(VariableDesignationSyntax syntax, TypeSymbol? expected, bool isMutable, bool assignment)
        => assignment
            ? BindVariableDesignationForAssignment(syntax, expected ?? Compilation.ErrorTypeSymbol, isMutable)
            : BindVariableDesignation(syntax, isMutable, expected);
}
