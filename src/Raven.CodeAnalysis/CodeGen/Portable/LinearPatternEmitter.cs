using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearPatternEmitter
{
    NamedTypeSymbol? PatternCollection(NamedTypeSymbol type, bool keyed);

    bool UseGraphemeChar { get; }

    NamedTypeSymbol PatternType(SpecialType specialType);

    bool EmitCandidate(BoundExpression expression);

    bool BindPattern(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax);

    bool RejectPattern(string detail, SyntaxNode syntax);
}
