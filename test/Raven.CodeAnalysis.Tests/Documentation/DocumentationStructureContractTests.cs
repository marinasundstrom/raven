using System.Xml.Linq;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationStructureContractTests
{
    [Fact]
    public void EntriesRetainValueEqualityAndNullableMembers()
    {
        var entry = new DocumentationEntry(null, "T:Example", "Body");
        Assert.Equal(entry, new DocumentationEntry(null, "T:Example", "Body"));
        Assert.Equal(entry.GetHashCode(), new DocumentationEntry(null, "T:Example", "Body").GetHashCode());
        Assert.NotEqual(entry, entry with { Content = "Other" });
        var (name, reference, content) = entry;
        Assert.Null(name);
        Assert.Equal("T:Example", reference);
        Assert.Equal("Body", content);
        Assert.Equal(new MarkdownDocumentationEntry(null, null, "Body"), new MarkdownDocumentationEntry(null, null, "Body"));
    }

    [Fact]
    public void NullDocumentationProducesInitializedEmptyStructure()
    {
        var result = DocumentationStructureExtractor.Extract(null);
        Assert.Equal(DocumentationFormat.Markdown, result.SourceFormat);
        Assert.Equal(string.Empty, result.Summary);
        Assert.Null(result.Returns);
        Assert.False(result.Parameters.IsDefault);
        Assert.Empty(result.Parameters);
        Assert.Equal(result, result with { });
        Assert.NotEqual(result, result with { Summary = "Other" });
        Assert.Empty(MarkdownDocumentationStructureExtractor.Extract(null).Exceptions);
    }

    [Fact]
    public void MarkdownParagraphsHeadingsAndTagsRemainDistinct()
    {
        var doc = DocumentationComment.Create(DocumentationFormat.Markdown,
            "Summary.\n\nMore detail.\n\n## Remarks\nHeading remark.\n## Returns\nHeading return.\n\n@param item Input.\n@returns Tag return.\n@see xref:T:Example");
        var result = DocumentationStructureExtractor.Extract(doc);
        Assert.Equal("Summary.", result.Summary);
        Assert.Equal("More detail.", result.AdditionalBody);
        Assert.Equal("Heading remark.", result.Remarks);
        Assert.Equal("Tag return.", result.Returns);
        Assert.Equal("item", Assert.Single(result.Parameters).Name);
        Assert.Equal("T:Example", Assert.Single(result.See).Reference);
        var markdown = MarkdownDocumentationStructureExtractor.Extract(doc);
        Assert.Equal(result.Summary, markdown.Summary);
        Assert.Equal(result.Body, markdown.Body);
        Assert.Equal(result.Returns, markdown.Returns);
        Assert.Equal(new MarkdownDocumentationEntry("item", "item", "Input."), Assert.Single(markdown.Parameters));
    }

    [Fact]
    public void XmlSectionsPreserveNamesAndNormalizeReferences()
    {
        var doc = DocumentationComment.Create(DocumentationFormat.Xml,
            "<summary>Use <see cref='T:Example'/> and <paramref name='item'/>.</summary>" +
            "<returns>Output.</returns><value>Value.</value><remarks>Remark.</remarks><example>Example.</example>" +
            "<param name='item'>Input.</param><typeparam name='T'>Type.</typeparam>" +
            "<exception cref='T:Failure'>Failure.</exception><see cref='T:Example'/>" +
            "<seealso cref='T:Other'/><inheritdoc cref='xref:M:Base.Run'/>");
        var result = DocumentationStructureExtractor.Extract(doc);
        Assert.Equal(DocumentationFormat.Xml, result.SourceFormat);
        Assert.Equal("Use Example and item.", result.Summary);
        Assert.Equal("Output.", result.Returns);
        Assert.Equal("Value.", result.Value);
        Assert.Equal("Remark.", result.Remarks);
        Assert.Equal("Example.", result.Example);
        Assert.Equal("M:Base.Run", result.InheritDocReference);
        Assert.Equal("item", Assert.Single(result.Parameters).Name);
        Assert.Equal("T", Assert.Single(result.TypeParameters).Name);
        Assert.Equal("T:Failure", Assert.Single(result.Exceptions).Reference);
        Assert.Equal("T:Other", Assert.Single(result.SeeAlso).Reference);
    }

    [Fact]
    public void MalformedXmlReturnsEmptyXmlStructure()
    {
        var result = DocumentationStructureExtractor.Extract(DocumentationComment.Create(DocumentationFormat.Xml, "<summary>"));
        Assert.Equal(DocumentationFormat.Xml, result.SourceFormat);
        Assert.Empty(result.Summary);
        Assert.Empty(result.Parameters);
    }

    [Theory]
    [InlineData(null, "")]
    [InlineData("  ", "")]
    [InlineData("# Title\r\n\r\n- **Bold** [label](target) and `code` with *italic* and _under_.", "Title\nBold label and code with italic and under.")]
    public void MarkdownPlainTextPreservesReplacementGroups(string? markdown, string expected)
        => Assert.Equal(expected, MarkdownDocumentationTextConverter.ToPlainText(markdown));

    [Fact]
    public void XmlInlineRenderingHandlesReferencesAndUnknownNodes()
    {
        Assert.Equal(string.Empty, XmlDocumentationTextExtractor.RenderElementBody(null));
        var element = XElement.Parse("<summary>A<!-- ignored --><see href='https://example.test'/> <seealso>fallback</seealso><br/><code>code</code> <unknown>text</unknown></summary>", LoadOptions.PreserveWhitespace);
        Assert.Equal("Ahttps://example.test fallback code text", XmlDocumentationTextExtractor.RenderElementBody(element));
    }
}
