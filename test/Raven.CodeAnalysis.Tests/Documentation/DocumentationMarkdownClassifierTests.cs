using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationMarkdownClassifierTests
{
    [Fact]
    public void Classify_RecognizesMarkdownConstructsAndKeepsCodeLiteral()
    {
        const string source = """
/// # Parsing
///
/// Uses [`Widget`](xref:T:Widget) and `@result`.
///
/// @result The parsed widget.
/// ```
/// @throws This is example code, not a tag.
/// ```
class Parser {}
""";

        var tree = SyntaxTree.ParseText(source);
        var trivia = tree.GetRoot()
            .DescendantTokens(descendIntoTrivia: true)
            .SelectMany(token => token.LeadingTrivia.Concat(token.TrailingTrivia))
            .Single(value => value.Kind == SyntaxKind.DocumentationCommentTrivia);

        var classifications = DocumentationMarkdownClassifier.Classify(trivia);
        var classifiedText = classifications
            .Select(classification => (
                Text: tree.GetText().ToString(classification.Span),
                classification.Kind))
            .ToArray();

        Assert.Contains(classifiedText, item => item is ("#", DocumentationMarkdownKind.Heading));
        Assert.Contains(classifiedText, item => item is ("[`Widget`](xref:T:Widget)", DocumentationMarkdownKind.Link));
        Assert.Contains(classifiedText, item => item is ("`@result`", DocumentationMarkdownKind.Code));
        Assert.Contains(classifiedText, item => item is ("@result", DocumentationMarkdownKind.Tag));
        Assert.Contains(classifiedText, item => item is ("@throws This is example code, not a tag.", DocumentationMarkdownKind.Code));
        Assert.DoesNotContain(
            classifiedText,
            item => item is ("@throws", DocumentationMarkdownKind.Tag));
    }
    [Theory]
    [InlineData("`[label](target)`", DocumentationMarkdownKind.Code)]
    [InlineData("``[label](target)``", DocumentationMarkdownKind.Code)]
    [InlineData("[`label`](target)", DocumentationMarkdownKind.Link)]
    public void InlineCodeAndLinksRespectOpeningDelimiter(string content, DocumentationMarkdownKind kind)
    {
        var classified = ClassifyText("/// " + content + "\nclass Example {}");
        Assert.Equal((content, kind), Assert.Single(classified));
    }

    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    public void FenceMatchingAndAbsoluteSpansRemainStable(string newline)
    {
        var source = "// prefix" + newline + string.Join(newline,
            "/// ~~~~", "/// @param inside", "/// ```", "/// @param stillInside",
            "/// ~~~~", "/// @param outside", "class Example {}");
        var classified = ClassifyText(source);
        Assert.Contains(("@param inside", DocumentationMarkdownKind.Code), classified);
        Assert.Contains(("@param stillInside", DocumentationMarkdownKind.Code), classified);
        Assert.Equal(1, classified.Count(item => item.Kind == DocumentationMarkdownKind.Tag));
    }

    [Fact]
    public void OrdinaryTriviaAndIncompleteConstructsProduceNoSpans()
    {
        Assert.Empty(DocumentationMarkdownClassifier.Classify(SyntaxFactory.Whitespace(" ")));
        Assert.Empty(ClassifyText("/// [unfinished and `unfinished\nclass Example {}"));
    }

    [Fact]
    public void UnmatchedCodeDelimiterDoesNotHideLaterLink()
    {
        var classified = ClassifyText("/// `unfinished [label](target)\nclass Example {}");
        Assert.Equal(("[label](target)", DocumentationMarkdownKind.Link), Assert.Single(classified));
    }

    [Fact]
    public void LinksAfterClosedCodeSpansAreStillClassified()
    {
        var classified = ClassifyText("/// `code` [label](target)\nclass Example {}");
        Assert.Equal(new[] { ("`code`", DocumentationMarkdownKind.Code), ("[label](target)", DocumentationMarkdownKind.Link) }, classified);
    }

    [Fact]
    public void ClassificationRecordsRetainValueSemantics()
    {
        var first = new DocumentationMarkdownClassification(new TextSpan(3, 5), DocumentationMarkdownKind.Code);
        var same = new DocumentationMarkdownClassification(new TextSpan(3, 5), DocumentationMarkdownKind.Code);
        Assert.Equal(first, same);
        Assert.Equal(first.GetHashCode(), same.GetHashCode());
        Assert.NotEqual(first, first with { Kind = DocumentationMarkdownKind.Link });
        var (span, kind) = first;
        Assert.Equal(3, span.Start);
        Assert.Equal(DocumentationMarkdownKind.Code, kind);
    }

    private static (string Text, DocumentationMarkdownKind Kind)[] ClassifyText(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var trivia = tree.GetRoot().DescendantTokens(descendIntoTrivia: true)
            .SelectMany(token => token.LeadingTrivia.Concat(token.TrailingTrivia))
            .Single(value => value.Kind == SyntaxKind.DocumentationCommentTrivia);
        var spans = DocumentationMarkdownClassifier.Classify(trivia);
        for (var i = 1; i < spans.Length; i++)
            Assert.True(spans[i - 1].Span.End <= spans[i].Span.Start);
        return spans.Select(item => (tree.GetText().ToString(item.Span), item.Kind)).ToArray();
    }

}

