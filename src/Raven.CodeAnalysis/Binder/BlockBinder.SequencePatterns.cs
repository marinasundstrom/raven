using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : SequencePatternServices
{
    TypeSymbol SequencePatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    TypeSymbol? SequencePatternServices.GetElementType(TypeSymbol input)
        => SequencePatternTypes.Element(Compilation, input);

    TypeSymbol SequencePatternServices.GetSliceType(TypeSymbol input, TypeSymbol element, int? length)
        => SequencePatternTypes.Slice(Compilation, input, element, length);

    BoundPattern SequencePatternServices.BindElement(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword)
        => keyword is { } binding
            ? BindPatternForAssignment(syntax, type, syntax, binding)
            : BindPositionalPatternElement(syntax, type);

    BoundDesignator? SequencePatternServices.BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        => BindWholePatternDesignation(syntax, type);

    void SequencePatternServices.ReportInvalidDeconstruction(TypeSymbol type, Location location)
        => ReportSequenceDeconstructionRequiresSequenceType(type, location);
}
