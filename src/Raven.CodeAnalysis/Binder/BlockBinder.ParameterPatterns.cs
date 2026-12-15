using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class BlockBinder : ParameterPatternServices
{
    internal ImmutableArray<BoundStatement> BindNamedParameterPatterns(MethodSymbol method)
        => NamedParameterBinding.Bind(this, _diagnostics, method);

    PatternAssignmentServices ParameterPatternServices.Assignments => this;

    private BoundPattern BindStructuralParameterPattern(
        PatternSyntax syntax, TypeSymbol inputType, SyntaxKind bindingKeyword)
    {
        var previousKeyword = _ambientPatternDeclarationBindingKeyword;
        _ambientPatternDeclarationBindingKeyword = bindingKeyword;
        try
        {
            return BindPattern(syntax, inputType);
        }
        finally
        {
            _ambientPatternDeclarationBindingKeyword = previousKeyword;
        }
    }

    private void ValidateParameterPattern(PatternSyntax syntax, TypeSymbol inputType, BoundPattern pattern)
        => ParameterPatternCoverage.Validate(this, _diagnostics, syntax, inputType, pattern);

    SequencePatternServices ParameterPatternServices.Sequence => this;

    PositionalPatternServices ParameterPatternServices.Positional => this;

    TypeSymbol ParameterPatternServices.Unwrap(TypeSymbol input) => UnwrapAlias(input);

    bool ParameterPatternServices.CanBeNull(TypeSymbol input) => CanBeNull(input);

    bool ParameterPatternServices.CanAssign(TypeSymbol target, TypeSymbol source) => IsAssignable(target, source, out _);

    bool ParameterPatternServices.Equivalent(TypeSymbol left, TypeSymbol right) => ArePatternTypesEquivalent(left, right);

    ImmutableArray<TypeSymbol> ParameterPatternServices.TupleElements(TypeSymbol input) => GetTupleElementTypes(input);

    BoundPattern? ParameterPatternServices.CachedPattern(PatternSyntax syntax) => TryGetCachedBoundNode(syntax) as BoundPattern;
}
