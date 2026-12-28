namespace Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

internal class TypeAnnotationClauseSyntaxParser : SyntaxParser
{
    public TypeAnnotationClauseSyntaxParser(ParseContext parent) : base(parent)
    {
    }

    private TypeSyntax ParseSignatureType()
    {
        var type = new NameSyntaxParser(this).ParseTypeName();
        if (type is PredefinedTypeSyntax && ConsumeToken(SyntaxKind.IsKeyword, out var keyword))
            return SyntaxFactory.InlineRangeType(type, keyword,
                new PatternSyntaxParser(this, allowWholePatternDesignation: false).ParseRefinementPattern());
        return type;
    }

    public TypeAnnotationClauseSyntax? ParseTypeAnnotation()
    {
        if (ConsumeToken(SyntaxKind.ColonToken, out var colonToken))
        {
            TypeSyntax type = ParseSignatureType();
            if (type.IsMissing)
            {
                AddDiagnostic(
                    DiagnosticInfo.Create(
                        CompilerDiagnostics.IdentifierExpected,
                        GetSpanOfPeekedToken()));
            }

            return SyntaxFactory.TypeAnnotationClause(colonToken, type);
        }

        return null;
    }

    public ArrowTypeClauseSyntax? ParseReturnTypeAnnotation()
    {
        if (ConsumeToken(SyntaxKind.ArrowToken, out var arrowToken))
        {
            var attributeLists = AttributeDeclarationParser.ParseAttributeLists(this);

            TypeSyntax type = ParseSignatureType();
            if (type.IsMissing)
            {
                AddDiagnostic(
                    DiagnosticInfo.Create(
                        CompilerDiagnostics.IdentifierExpected,
                        GetSpanOfPeekedToken()));
            }

            return SyntaxFactory.ArrowTypeClause(arrowToken, attributeLists, type);
        }

        return null;
    }
}
