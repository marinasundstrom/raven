using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class TokenWidthTests
{
    [Theory]
    [InlineData("foo", SyntaxKind.IdentifierToken, 0, 0)]
    [InlineData("unit", SyntaxKind.UnitKeyword, 0, 0)]
    [InlineData("22", SyntaxKind.NumericLiteralToken, 0, 0)]
    [InlineData("  foo", SyntaxKind.IdentifierToken, 2, 0)]
    [InlineData("foo  ", SyntaxKind.IdentifierToken, 0, 2)]
    public void TokenWidthExcludesSurroundingTrivia(string source, SyntaxKind kind, int leading, int trailing)
    {
        var parser = new BaseParseContext(new Lexer(new StringReader(source)));
        var token = parser.ReadToken();

        Assert.Equal(kind, token.Kind);
        Assert.Equal(leading, token.LeadingTrivia.FullWidth);
        Assert.Equal(trailing, token.TrailingTrivia.FullWidth);
        Assert.Equal(source.Length - leading - trailing, token.Width);
        Assert.Equal(source.Length, token.FullWidth);
        Assert.Equal(source.Length, parser.Position);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.ReadToken().Kind);
    }

    [Theory]
    [InlineData("if (foo)  {\n    if(x) {}\n}")]
    [InlineData("if (foo)  {\n    if(x) {\n\n    } \n    else {}\n}")]
    [InlineData("{ \r\n\r\n}")]
    public void NestedBlockTokensPreserveWhitespaceAndBlankLines(string source)
    {
        var root = SyntaxTree.ParseText(source).GetRoot();

        Assert.Equal(source, string.Concat(root.DescendantTokens().Select(token => token.ToFullString())));
    }
}
