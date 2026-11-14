using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationDisplayFormatterTests
{
    [Fact]
    public void XmlDocumentation_IsRenderedAsMarkdownSections()
    {
        var comment = DocumentationComment.Create(
            DocumentationFormat.Xml,
            """
<summary>
Creates a stored property declaration with an initializer.
</summary>
<remarks>
Alias for <c>PropertyDeclaration</c>. Prefer the canonical factory name unless the alias is clearer at the call site.
</remarks>
""");

        var formatted = DocumentationDisplayFormatter.FormatForMarkdown(comment);

        formatted.ShouldNotBeNull();
        formatted.ShouldContain("Creates a stored property declaration with an initializer.");
        formatted.ShouldContain("**Remarks**");
        formatted.ShouldContain("`PropertyDeclaration`");
        formatted.ShouldNotContain("<summary>");
        formatted.ShouldNotContain("<remarks>");
    }

    [Fact]
    public void MarkdownDocumentationTags_AreRenderedAsStructuredSections()
    {
        var comment = DocumentationComment.Create(
            DocumentationFormat.Markdown,
            """
Parses a widget title.

@param text Input text to parse for [Widget](xref:T:Samples.Docs.Widget).
@returns The parsed title.
@remarks This is culture-invariant.
@see xref:M:Samples.Docs.Widget.GetTitle
""");

        var formatted = DocumentationDisplayFormatter.FormatForMarkdown(comment);

        formatted.ShouldNotBeNull();
        formatted.ShouldContain("Parses a widget title.");
        formatted.ShouldContain("**Parameters**");
        formatted.ShouldContain("`text`");
        formatted.ShouldContain("**Returns**");
        formatted.ShouldContain("The parsed title.");
        formatted.ShouldContain("**Remarks**");
        formatted.ShouldContain("`Widget`");
        formatted.ShouldContain("`Samples.Docs.Widget.GetTitle`");
        formatted.ShouldNotContain("@param");
        formatted.ShouldNotContain("xref:");
    }

    [Fact]
    public void MarkdownDocumentation_WithLinkMode_EmitsRavenDocLinks()
    {
        var comment = DocumentationComment.Create(
            DocumentationFormat.Markdown,
            """
See [Widget](xref:T:Samples.Docs.Widget).

@see xref:M:Samples.Docs.Widget.GetTitle
""");

        var formatted = DocumentationDisplayFormatter.FormatForMarkdown(comment, linkXrefs: true);

        formatted.ShouldNotBeNull();
        formatted.ShouldContain("[Widget](raven-doc:///");
        formatted.ShouldContain("target=T%3ASamples.Docs.Widget");
        formatted.ShouldContain("target=M%3ASamples.Docs.Widget.GetTitle");
    }

    [Fact]
    public void MarkdownDocumentation_RecognizedHeadingSections_AreNotDuplicatedInDisplay()
    {
        var comment = DocumentationComment.Create(
            DocumentationFormat.Markdown,
            """
Prints information about [Widget](xref:T:Samples.Docs.Widget) values.

### Remarks

This consumer project exists to exercise cross-project documentation links
and metadata loading scenarios.
""");

        var formatted = DocumentationDisplayFormatter.FormatForMarkdown(comment);

        formatted.ShouldNotBeNull();
        formatted.ShouldContain("Prints information about `Widget` values.");
        formatted.ShouldContain("**Remarks**");
        formatted.ShouldContain("This consumer project exists to exercise cross-project documentation links");
        formatted.ShouldNotContain("### Remarks");
        formatted.Split("**Remarks**", StringSplitOptions.None).Length.ShouldBe(2);
    }

    [Fact]
    public void MarkdownDocumentation_FreeformBody_IsPreservedWithoutSyntheticRemarks()
    {
        var comment = DocumentationComment.Create(
            DocumentationFormat.Markdown,
            """
Represents a result value.

## Usage

```raven
let result: Result<int, string> = Ok(42)
```
""");

        var formatted = DocumentationDisplayFormatter.FormatForMarkdown(comment);

        formatted.ShouldNotBeNull();
        formatted.Split("## Usage", StringSplitOptions.None).Length.ShouldBe(2);
        formatted.Split("```raven", StringSplitOptions.None).Length.ShouldBe(2);
        formatted.ShouldNotContain("**Remarks**");
    }
    [Theory]
    [InlineData("")]
    [InlineData("   ")]
    public void EmptyDocumentationDoesNotProduceDisplayText(string content)
    {
        Assert.Null(DocumentationDisplayFormatter.FormatForMarkdown(null));
        Assert.Null(DocumentationDisplayFormatter.FormatForMarkdown(DocumentationComment.Create(DocumentationFormat.Markdown, content)));
    }

    [Theory]
    [InlineData("<summary>")]
    [InlineData("<unknown>Unrecognized</unknown>")]
    public void UnrenderableXmlFallsBackToFencedSource(string content)
    {
        var comment = DocumentationComment.Create(DocumentationFormat.Xml, content);
        Assert.Equal("```xml\n" + content + "\n```", DocumentationDisplayFormatter.FormatForMarkdown(comment));
    }

    [Fact]
    public void XmlParagraphsAndInlineReferencesPreserveDisplayStructure()
    {
        var comment = DocumentationComment.Create(DocumentationFormat.Xml,
            "<summary>First.<para>Second <see cref='T:Example'/> and <paramref name='item'/>.</para>Third <see href='https://example.test'>label</see>.</summary>");
        Assert.Equal("First.\n\nSecond `Example` and `item`.\n\nThird [label](https://example.test).",
            DocumentationDisplayFormatter.FormatForMarkdown(comment));
    }

    [Fact]
    public void XmlNamedSectionsFilterEmptyEntries()
    {
        var comment = DocumentationComment.Create(DocumentationFormat.Xml,
            "<summary>Summary.</summary><typeparam name='T'>Type.</typeparam><param name='item'>Input.</param>" +
            "<param name='empty'></param><param>Unnamed.</param><returns>Output.</returns>" +
            "<exception cref='T:Failure'>Fails.</exception>");
        var result = DocumentationDisplayFormatter.FormatForMarkdown(comment)!;
        Assert.Contains("**Type Parameters**\n\n- `T`: Type.", result);
        Assert.Contains("**Parameters**\n\n- `item`: Input.", result);
        Assert.Contains("**Returns**\n\nOutput.", result);
        Assert.Contains("**Exceptions**\n\n- `Failure`: Fails.", result);
        Assert.DoesNotContain("empty", result);
        Assert.DoesNotContain("Unnamed", result);
    }

    [Fact]
    public void MarkdownLinksEncodeTargetAndDisplayLabelSeparately()
    {
        var comment = DocumentationComment.Create(DocumentationFormat.Markdown, "See [A & B](xref:T:Example<T>).");
        Assert.Equal("See `A & B`.", DocumentationDisplayFormatter.FormatForMarkdown(comment));
        Assert.Equal("See [A & B](raven-doc:///xref.md?target=T%3AExample%3CT%3E&label=A%20%26%20B).",
            DocumentationDisplayFormatter.FormatForMarkdown(comment, linkXrefs: true));
    }

}
