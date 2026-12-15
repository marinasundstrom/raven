using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : VariablePatternServices
{
    SyntaxKind VariablePatternServices.AmbientKeyword => _ambientPatternDeclarationBindingKeyword;

    PositionalPatternServices VariablePatternServices.Positional => this;

    TypeSymbol VariablePatternServices.ResolveAnnotation(TypeSyntax syntax)
        => EnsureTypeAccessible(BindTypeSyntaxAndReport(syntax), syntax.GetLocation());

    bool VariablePatternServices.PatternMatches(TypeSymbol input, TypeSymbol declared)
        => PatternCanMatch(input, declared);

    void VariablePatternServices.ReportMismatch(TypeSymbol input, TypeSymbol declared, Location location)
        => ReportCannotConvertFromTypeToType(input, declared, location);

    void VariablePatternServices.CacheDesignation(VariableDesignationSyntax syntax, BoundDesignator designator)
        => CacheBoundNode(syntax, designator);

    private void ReportTypedPatternBindingsMissingKeyword(TypedVariableDesignationSyntax typed, bool hasAmbientBindingKeyword)
        => VariablePatternBinding.CheckKeywords(_diagnostics, typed, hasAmbientBindingKeyword);

    private BoundPattern BindVariablePattern(VariablePatternSyntax syntax, TypeSymbol? expectedType)
        => VariablePatternBinding.Bind(this, _diagnostics, syntax, expectedType);

    private BoundPattern BindVariableDesignation(VariableDesignationSyntax syntax, bool isMutable, TypeSymbol? expectedType)
        => VariablePatternBinding.BindVariable(this, _diagnostics, syntax, isMutable, expectedType);

    private BoundPattern BindPositionalPatternElementDesignation(PositionalPatternElementSyntax element, BoundPattern pattern)
        => VariablePatternBinding.BindNamedElement(this, _diagnostics, element, pattern);

    private BoundDesignator? BindWholePatternDesignation(VariableDesignationSyntax? designation, TypeSymbol expectedType)
        => VariablePatternBinding.BindWhole(this, designation, expectedType);
}
