using System.Xml.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class XmlDocumentationReaderContractTests : IDisposable
{
    private readonly string _directory = Path.Combine(Path.GetTempPath(), "RavenXmlDocs_" + Guid.NewGuid().ToString("N"));

    public XmlDocumentationReaderContractTests() => Directory.CreateDirectory(_directory);

    public void Dispose() => Directory.Delete(_directory, recursive: true);

    private string Write(string xml)
    {
        File.WriteAllText(Path.Combine(_directory, "Library.xml"), xml);
        return Path.Combine(_directory, "Library.dll");
    }

    [Fact]
    public void ReaderPreservesXmlAndUsesOrdinalMemberIds()
    {
        var path = Write("""
            <doc><members>
              <member name="T:Example"><summary> Before <c>code</c> after </summary></member>
              <member name="T:example"><summary>Lowercase</summary></member>
              <member><summary>Ignored</summary></member>
            </members></doc>
            """);
        var reader = Assert.IsType<FrameworkXmlDocumentationFile>(FrameworkXmlDocumentationFile.TryLoad(path));
        Assert.True(reader.TryGetMember("T:Example", out var first));
        Assert.NotNull(first);
        Assert.True(reader.TryGetMember("T:Example", out var repeated));
        Assert.Same(first, repeated);
        Assert.Equal("<summary> Before <c>code</c> after </summary>", XmlDocumentationMarkdownFormatter.GetXmlContent(first!));
        Assert.True(reader.TryGetMember("T:example", out var second));
        Assert.NotSame(first, second);
        Assert.False(reader.TryGetMember("T:EXAMPLE", out var absent));
        Assert.Null(absent);
    }

    [Theory]
    [InlineData("")]
    [InlineData("<doc>")]
    [InlineData("<doc/>")]
    [InlineData("<doc><members/></doc>")]
    [InlineData("<doc><members><member name=' '/></members></doc>")]
    [InlineData("<doc><members><member name='T:A'/><member name='T:A'/></members></doc>")]
    public void InvalidOrEmptySidecarsAreIgnored(string xml)
        => Assert.Null(FrameworkXmlDocumentationFile.TryLoad(Write(xml)));

    [Fact]
    public void MissingSidecarIsIgnored()
        => Assert.Null(FrameworkXmlDocumentationFile.TryLoad(Path.Combine(_directory, "Absent.dll")));

    [Theory]
    [InlineData("<summary>See <see cref='T:System.String'/> and <see langword='null'/>.</summary>", "See `System.String` and `null`.")]
    [InlineData("<summary>Use <paramref name='value'/> with <typeparamref name='T'/>.</summary>", "Use `value` with `T`.")]
    [InlineData("<summary><see cref='M:Thing.#ctor'/></summary>", "`Thing.ctor`")]
    [InlineData("<summary>A<para>B</para><para>C</para></summary>", "A\n\nB\n\nC")]
    [InlineData("<summary> A<br/> B </summary>", "A\nB")]
    [InlineData("<summary><c> code </c></summary>", "`code`")]
    [InlineData("<unknown>Fallback <b>content</b><!-- ignored --></unknown>", "Fallback content")]
    [InlineData("<summary> </summary>", "")]
    public void FormatterPreservesInlineMarkupAndFallback(string xml, string expected)
        => Assert.Equal(expected, XmlDocumentationMarkdownFormatter.Format(XElement.Parse("<member>" + xml + "</member>", LoadOptions.PreserveWhitespace)));

    [Fact]
    public void FormatterKeepsSectionOrderAndOmitsEmptyParameters()
    {
        var member = XElement.Parse("""
            <member>
              <summary>Summary</summary>
              <typeparam name="T">Type</typeparam>
              <param name="value">Value</param><param name="empty"/>
              <returns>Returned</returns><value>Property</value>
              <remarks>Remark</remarks><example>Example</example>
              <exception cref="T:Failure">Bad</exception><exception>Other</exception>
            </member>
            """);
        Assert.Equal("Summary\n\n**Type Parameters**\n- `T`: Type\n\n**Parameters**\n- `value`: Value\n\n**Returns**\nReturned\n\n**Value**\nProperty\n\n**Remarks**\nRemark\n\n**Example**\nExample\n\n**Exceptions**\n- `Failure`: Bad\n- Other", XmlDocumentationMarkdownFormatter.Format(member));
        Assert.Equal("", XmlDocumentationMarkdownFormatter.RenderElementBody(null));
        Assert.Equal("```text\nvalue()\n```", XmlDocumentationMarkdownFormatter.RenderElementBody(XElement.Parse("<summary><code> value() </code></summary>")));
    }
}
