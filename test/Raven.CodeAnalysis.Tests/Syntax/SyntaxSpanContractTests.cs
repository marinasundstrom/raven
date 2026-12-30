using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Syntax;

[Trait("Target", "Shared")]
public sealed class SyntaxSpanContractTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MissingBoundaryTokensKeepInteriorTriviaInsideTheNode(bool missingOpen, bool missingClose)
    {
        var open = missingOpen
            ? SyntaxFactory.MissingToken(SyntaxKind.OpenParenToken)
            : SyntaxFactory.Token(SyntaxKind.OpenParenToken);
        var close = missingClose
            ? SyntaxFactory.MissingToken(SyntaxKind.CloseParenToken)
            : SyntaxFactory.Token(SyntaxKind.CloseParenToken);
        var identifier = SyntaxFactory.Identifier("value")
            .WithLeadingTrivia(SyntaxFactory.Whitespace("  "))
            .WithTrailingTrivia(SyntaxFactory.Whitespace("   "));
        var node = SyntaxFactory.ParenthesizedExpression(open, SyntaxFactory.IdentifierName(identifier), close);
        var expectedWidth = 10 + (missingOpen ? 0 : 1) + (missingClose ? 0 : 1);

        Assert.Equal(new TextSpan(0, expectedWidth), node.FullSpan);
        Assert.Equal(node.FullSpan, node.Span);
        Assert.Empty(node.GetLeadingTrivia());
        Assert.Empty(node.GetTrailingTrivia());
        Assert.False(node.HasLeadingTrivia);
        Assert.False(node.HasTrailingTrivia);
        Assert.Equal(missingOpen ? SyntaxKind.IdentifierToken : SyntaxKind.OpenParenToken, node.GetFirstToken().Kind);
        Assert.Equal(SyntaxKind.OpenParenToken, node.GetFirstToken(includeZeroWidth: true).Kind);
        Assert.Equal(missingClose ? SyntaxKind.IdentifierToken : SyntaxKind.CloseParenToken, node.GetLastToken().Kind);
        Assert.Equal(SyntaxKind.CloseParenToken, node.GetLastToken(includeZeroWidth: true).Kind);
    }

    [Fact]
    public void TriviaOnMissingBoundaryTokensRemainsExteriorTrivia()
    {
        var open = SyntaxFactory.MissingToken(SyntaxKind.OpenParenToken)
            .WithLeadingTrivia(SyntaxFactory.Whitespace("  "));
        var close = SyntaxFactory.MissingToken(SyntaxKind.CloseParenToken)
            .WithTrailingTrivia(SyntaxFactory.Whitespace("   "));
        var node = SyntaxFactory.ParenthesizedExpression(open, SyntaxFactory.IdentifierName("value"), close);

        Assert.Equal(new TextSpan(0, 10), node.FullSpan);
        Assert.Equal(new TextSpan(2, 5), node.Span);
        Assert.Equal("  ", Assert.Single(node.GetLeadingTrivia()).ToString());
        Assert.Equal("   ", Assert.Single(node.GetTrailingTrivia()).ToString());
        Assert.True(node.HasLeadingTrivia);
        Assert.True(node.HasTrailingTrivia);
    }

    [Theory]
    [InlineData("")]
    [InlineData("   ")]
    [InlineData("// comment\n")]
    public void EmptyAndTriviaOnlyRootsHaveBoundedSpans(string source)
    {
        var root = SyntaxTree.ParseText(source).GetRoot();
        Assert.Equal(new TextSpan(0, source.Length), root.FullSpan);
        Assert.InRange(root.Span.Start, root.FullSpan.Start, root.FullSpan.End);
        Assert.InRange(root.Span.End, root.Span.Start, root.FullSpan.End);
        Assert.Equal(new TextSpan(source.Length, 0), root.Span);
    }
}
