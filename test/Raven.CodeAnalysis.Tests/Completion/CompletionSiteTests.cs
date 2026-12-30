using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionSiteTests
{
    [Theory]
    [InlineData("|", true)]
    [InlineData("  \t|", true)]
    [InlineData("previous\r\n  |", true)]
    [InlineData("previous\r\t|", true)]
    [InlineData("previous\n|next", true)]
    [InlineData("previous  |", false)]
    [InlineData("ret|ired", false)]
    public void IndentationOnlyForcesInsertionOnAnEmptyLinePrefix(string marked, bool insert)
    {
        var site = Create(marked);
        Assert.Equal(insert, site.ForceInsertionAtCaret);
        Assert.Equal(marked.IndexOf('|'), site.Position);
        Assert.False(site.IsNonCode);
    }

    [Theory]
    [InlineData("ret|ired", "return", 0, 7)]
    [InlineData("let x = VA|lue", "var", 8, 5)]
    [InlineData("other\r\n  |", "let", 9, 0)]
    [InlineData("name |", "return", 5, 0)]
    [InlineData("|", "return", 0, 0)]
    [InlineData("call(|", "const", 5, 0)]
    public void FallbackMatchesOnlyTheTypedPrefixAndReplacesTheIdentifier(string marked, string keyword, int start, int length)
    {
        var items = Create(marked).GetFallback();
        var item = Assert.Single(items, item => item.DisplayText == keyword);
        Assert.Equal(keyword, item.InsertionText);
        Assert.Equal(new TextSpan(start, length), item.ReplacementSpan);
        if (length != 0)
            Assert.Single(items);
    }

    [Theory]
    [InlineData("// ret|")]
    [InlineData("/// |docs")]
    [InlineData("x // re|t")]
    [InlineData("/* | */")]
    [InlineData("/* ret|")]
    [InlineData("let x = \"ret|\"")]
    [InlineData("let x = \"hello ${name} ret|\"")]
    [InlineData("let x = 'r|'")]
    [InlineData("let x = \"\"\"\nret|\n\"\"\"")]
    public void FallbackIsSuppressedInCommentsAndLiteralText(string marked)
    {
        var site = Create(marked);
        Assert.True(site.IsNonCode);
        Assert.Empty(site.GetFallback());
    }

    [Theory]
    [InlineData("/* done */|")]
    [InlineData("// done\n|")]
    [InlineData("let x = \"hello ${ret|}\"")]
    [InlineData("let x = 'r'|")]
    [InlineData("let x = \"\"\"\ndone\n\"\"\"|")]
    public void CodeBoundariesRemainAvailable(string marked)
        => Assert.False(Create(marked).IsNonCode);

    private static CompletionSite Create(string marked)
    {
        var position = marked.IndexOf('|');
        return CompletionSite.Create(SyntaxTree.ParseText(marked.Remove(position, 1)), position);
    }
}
