using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SyntaxAncestorTests
{
    [Fact]
    public void NodeIncludesItselfAndTokenStartsAtItsParent()
    {
        var root = SyntaxTree.ParseText("let answer = 42").GetRoot();
        var token = root.GetFirstToken();
        var parent = Assert.IsAssignableFrom<SyntaxNode>(token.Parent);

        Assert.Same(parent, parent.GetAncestor<SyntaxNode>());
        Assert.Same(parent, token.GetAncestor<SyntaxNode>());
        Assert.Same(root, token.GetAncestor<CompilationUnitSyntax>());
        Assert.Null(parent.GetAncestor<MatchArmSyntax>());
    }

    [Fact]
    public void AbsentNodeAndDetachedTokenHaveNoAncestor()
    {
        SyntaxNode? node = null;
        Assert.Null(node.GetAncestor<SyntaxNode>());
        Assert.Null(SyntaxFactory.Identifier("answer").GetAncestor<SyntaxNode>());
        Assert.Null(default(SyntaxToken).GetAncestor<SyntaxNode>());
    }
}
