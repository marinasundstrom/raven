using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Syntax;

[Trait("Target", "Shared")]
public sealed class CollectionLiteralSyntaxTests
{
    [Theory]
    [InlineData("[1, 2]")]
    [InlineData("[\"a\": 1]")]
    public void OrdinaryLiteralPreservesBracketSyntax(string literal)
    {
        var tree = SyntaxTree.ParseText($"let values = {literal}");
        Assert.Empty(tree.GetDiagnostics());
        var collection = Assert.Single(tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>());
        Assert.Equal(SyntaxKind.OpenBracketToken, collection.OpenBracketToken.Kind);
        Assert.Equal(SyntaxKind.CloseBracketToken, collection.CloseBracketToken.Kind);
        Assert.Equal(literal, collection.ToString());
    }

    [Theory]
    [InlineData("![1, 2]")]
    [InlineData("![\"a\": 1]")]
    public void BangIsOrdinaryNegationOfTheLiteral(string expression)
    {
        var tree = SyntaxTree.ParseText($"let values = {expression}");
        Assert.Empty(tree.GetDiagnostics());
        var collection = Assert.Single(tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>());
        Assert.Equal(SyntaxKind.LogicalNotExpression, collection.Parent!.Kind);
    }

    [Fact]
    public void SyntaxApiDoesNotClaimCollectionMutability()
    {
        Assert.Null(typeof(CollectionExpressionSyntax).GetProperty("ExclamationToken"));
        Assert.Null(typeof(CollectionExpressionSyntax).GetProperty("IsMutableByDefault"));
        Assert.Null(typeof(CollectionExpressionSyntax).GetProperty("IsImmutableByDefault"));
    }
}
