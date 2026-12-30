using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SymbolDeclarationUtilityContractTests
{
    [Fact]
    public void EmptyDeclarationsDoNotMatch()
    {
        var node = Nodes()[0];
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSyntax(Owner(), node));
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSpan(Owner(), node));
    }

    [Fact]
    public void MatchingDeclarationCanFollowAnotherDeclaration()
    {
        var nodes = Nodes();
        var owner = Owner(nodes[0].GetReference(), nodes[1].GetReference());
        Assert.True(SymbolDeclarationUtilities.HasDeclaringSyntax(owner, nodes[1]));
        Assert.True(SymbolDeclarationUtilities.HasDeclaringSpan(owner, nodes[1]));
        var firstOnly = Owner(nodes[0].GetReference());
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSyntax(firstOnly, nodes[1]));
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSpan(firstOnly, nodes[1]));
    }

    [Fact]
    public void EqualOffsetsInDifferentTreesAreDifferentDeclarations()
    {
        var first = Nodes()[0];
        var second = Nodes()[0];
        Assert.Equal(first.Span, second.Span);
        var owner = Owner(first.GetReference());
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSyntax(owner, second));
        Assert.False(SymbolDeclarationUtilities.HasDeclaringSpan(owner, second));
    }

    [Fact]
    public void SpanBackedReferenceMatchesItsTreeAndDeclaration()
    {
        var node = Nodes()[1];
        var owner = Owner(new SyntaxReference(node.SyntaxTree, node.Span));
        Assert.True(SymbolDeclarationUtilities.HasDeclaringSpan(owner, node));
        Assert.True(SymbolDeclarationUtilities.HasDeclaringSyntax(owner, node));
    }

    private static ClassDeclarationSyntax[] Nodes() => SyntaxTree.ParseText("class First {}\nclass Second {}")
        .GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().ToArray();

    private static Symbol Owner(params SyntaxReference[] references)
    {
        var symbol = Make<Symbol>(SymbolKind.Type, "Owner");
        Set(symbol, "get_DeclaringSyntaxReferences", references.ToImmutableArray());
        return symbol;
    }
}
