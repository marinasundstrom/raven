using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Syntax;

[Trait("Target", "Shared")]
public sealed class BoundaryTokenContractTests
{
    [Theory]
    [InlineData("", false, SyntaxKind.PublicKeyword)]
    [InlineData("", true, SyntaxKind.PublicKeyword)]
    [InlineData("[A]", false, SyntaxKind.OpenBracketToken)]
    [InlineData("[A]", true, SyntaxKind.OpenBracketToken)]
    [InlineData("#[A]", false, SyntaxKind.HashToken)]
    [InlineData("#[A]", true, SyntaxKind.HashToken)]
    public void AbsentAttributePrefixDoesNotHideDocumentation(string attribute, bool namespaced, SyntaxKind firstKind)
    {
        var tree = SyntaxTree.ParseText((namespaced ? "namespace Example\n" : "") + "/// Summary\n" + attribute + "\npublic macro M() {}");
        var declaration = tree.GetRoot().DescendantNodes().OfType<MacroDeclarationSyntax>().Single();
        Assert.Equal(firstKind, declaration.GetFirstToken(includeZeroWidth: true).Kind);
        Assert.True(declaration.HasLeadingTrivia);
        Assert.Contains(declaration.GetLeadingTrivia(), trivia => trivia.Kind == SyntaxKind.DocumentationCommentTrivia);
        var rewritten = declaration.WithLeadingTrivia(SyntaxFactory.Whitespace("  "));
        Assert.Equal("  ", Assert.Single(rewritten.GetLeadingTrivia()).ToString());
        Assert.Equal(firstKind, rewritten.GetFirstToken(includeZeroWidth: true).Kind);
        Assert.Contains(declaration.GetLeadingTrivia(), trivia => trivia.Kind == SyntaxKind.DocumentationCommentTrivia);
    }

    [Fact]
    public void AbsentTerminatorDoesNotHideTrailingTrivia()
    {
        var declaration = SyntaxTree.ParseText("public macro M() {}").GetRoot().DescendantNodes().OfType<MacroDeclarationSyntax>().Single();
        var body = declaration.Body!;
        declaration = declaration.WithBody(body.WithCloseBraceToken(body.CloseBraceToken.WithTrailingTrivia(SyntaxFactory.Whitespace("  "))))
            .WithTerminatorToken(SyntaxFactory.Token(SyntaxKind.None));
        Assert.Equal(SyntaxKind.CloseBraceToken, declaration.GetLastToken(includeZeroWidth: true).Kind);
        Assert.Equal("  ", Assert.Single(declaration.GetTrailingTrivia()).ToString());
        Assert.True(declaration.HasTrailingTrivia);
        var rewritten = declaration.WithTrailingTrivia(SyntaxFactory.Whitespace("   "));
        Assert.Equal("   ", Assert.Single(rewritten.GetTrailingTrivia()).ToString());
        Assert.Equal(SyntaxKind.CloseBraceToken, rewritten.GetLastToken(includeZeroWidth: true).Kind);
    }

    [Theory]
    [InlineData(false, SyntaxKind.IdentifierToken)]
    [InlineData(true, SyntaxKind.OpenParenToken)]
    public void MissingTokenTriviaDoesNotCountAsTokenWidth(bool includeZeroWidth, SyntaxKind expected)
    {
        var open = SyntaxFactory.MissingToken(SyntaxKind.OpenParenToken).WithLeadingTrivia(SyntaxFactory.Whitespace("  "));
        var node = SyntaxFactory.ParenthesizedExpression(open, SyntaxFactory.IdentifierName("value"), SyntaxFactory.Token(SyntaxKind.CloseParenToken));
        Assert.Equal(expected, node.GetFirstToken(includeZeroWidth).Kind);
        Assert.Equal("  ", Assert.Single(node.GetLeadingTrivia()).ToString());
    }
}
