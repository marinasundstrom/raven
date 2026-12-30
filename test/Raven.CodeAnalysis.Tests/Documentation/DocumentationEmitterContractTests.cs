using System.Text.Json;
using System.Xml.Linq;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationEmitterContractTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), "raven-emitter-" + Guid.NewGuid().ToString("N"));

    [Fact]
    public void ManifestValueEqualityDoesNotDependOnArrayStorage()
    {
        var first = new DocumentationManifest(1, "Library", "markdown", "doc-comment-id", "invariant", "symbols");
        var second = new DocumentationManifest(1, "Library", "markdown", "doc-comment-id", "invariant", "symbols");
        Assert.Equal(first, second);
        Assert.Equal(first.GetHashCode(), second.GetHashCode());
        Assert.Equal(new[] { "invariant" }, first.Locales);
        first.Locales[0] = "changed";
        Assert.Equal("invariant", first.Locales[0]);
    }

    [Fact]
    public void MarkdownWritesManifestAndHashedMembersAndReplacesPreviousOutput()
    {
        Directory.CreateDirectory(Path.Combine(_root, "Library.docs"));
        File.WriteAllText(Path.Combine(_root, "Library.docs", "stale.txt"), "old");
        const string id = "T:Example.Widget";
        var output = ExternalDocumentationEmitter.WriteMarkdownDocumentation("Library", Path.Combine(_root, "Library.dll"),
            [Entry(id, DocumentationFormat.Markdown, "A **widget**.")]);
        Assert.Equal(Path.Combine(_root, "Library.docs"), output);
        Assert.False(File.Exists(Path.Combine(output, "stale.txt")));
        using var json = JsonDocument.Parse(File.ReadAllText(Path.Combine(output, "manifest.json")));
        var manifest = json.RootElement;
        Assert.Equal(1, manifest.GetProperty("formatVersion").GetInt32());
        Assert.Equal("Library", manifest.GetProperty("assemblyName").GetString());
        Assert.Equal("markdown", manifest.GetProperty("documentationFormat").GetString());
        Assert.Equal("doc-comment-id", manifest.GetProperty("idFormat").GetString());
        Assert.Equal("invariant", manifest.GetProperty("defaultLocale").GetString());
        Assert.Equal("invariant", manifest.GetProperty("locales")[0].GetString());
        Assert.Equal("symbols", manifest.GetProperty("symbolsPath").GetString());
        var file = Assert.Single(Directory.GetFiles(Path.Combine(output, "invariant", "symbols", "T")));
        Assert.Equal(DocumentationCommentIdBuilder.GetMarkdownPathHash(id) + ".md", Path.GetFileName(file));
        var markdown = File.ReadAllText(file);
        Assert.Contains("xref: " + id, markdown);
        Assert.EndsWith("A **widget**.", markdown);
    }

    [Fact]
    public void XmlSortsMembersEscapesNamesAndPreservesValidFragments()
    {
        var output = ExternalDocumentationEmitter.WriteXmlDocumentation("A&B", Path.Combine(_root, "nested", "Library.dll"),
            [Entry("T:Z", DocumentationFormat.Xml, "<summary>Last &amp; safe</summary><remarks>More</remarks>"),
             Entry("T:A<B>", DocumentationFormat.Xml, "<broken>"),
             Entry("T:M", DocumentationFormat.Xml, " ")]);
        Assert.EndsWith("Library.xml", output);
        var doc = XDocument.Load(output);
        Assert.Equal("A&B", doc.Root!.Element("assembly")!.Element("name")!.Value);
        var members = doc.Root.Element("members")!.Elements("member").ToArray();
        Assert.Equal(new[] { "T:A<B>", "T:M", "T:Z" }, members.Select(m => (string?)m.Attribute("name")));
        Assert.Equal("<broken>", members[0].Element("summary")!.Value);
        Assert.Equal("", members[1].Element("summary")!.Value);
        Assert.Equal("Last & safe", members[2].Element("summary")!.Value);
        Assert.Equal("More", members[2].Element("remarks")!.Value);
    }

    [Fact]
    public void MarkdownSectionsBecomeXmlElements()
    {
        var content = "Summary **text**.\n\n@param value Input.\n@typeparam T Type.\n@returns Result.\n@remarks More.\n@throws System.Exception Failed.";
        var output = ExternalDocumentationEmitter.WriteXmlDocumentation("Library", Path.Combine(_root, "Library"),
            [Entry("M:Example.Run", DocumentationFormat.Markdown, content)]);
        var member = XDocument.Load(output).Descendants("member").Single();
        Assert.Equal("Summary text.", member.Element("summary")!.Value);
        Assert.Equal("Input.", member.Element("param")!.Value);
        Assert.Equal("value", (string?)member.Element("param")!.Attribute("name"));
        Assert.Equal("Type.", member.Element("typeparam")!.Value);
        Assert.Equal("Result.", member.Element("returns")!.Value);
        Assert.Equal("More.", member.Element("remarks")!.Value);
        Assert.Equal("Failed.", member.Element("exception")!.Value);
    }

    [Theory]
    [InlineData("")]
    [InlineData(" ")]
    public void EmptyPathsAreRejectedBeforeWriting(string outputPath)
    {
        Assert.Throws<ArgumentException>(() => ExternalDocumentationEmitter.WriteMarkdownDocumentation("Library", outputPath, []));
        Assert.Throws<ArgumentException>(() => ExternalDocumentationEmitter.WriteXmlDocumentation("Library", outputPath, []));
    }

    [Theory]
    [InlineData("Library")]
    [InlineData("Library.DOCS")]
    public void MarkdownPreservesDirectoryAndDocsPaths(string name)
    {
        var outputPath = Path.Combine(_root, name);
        Assert.Equal(outputPath, ExternalDocumentationEmitter.WriteMarkdownDocumentation("Library", outputPath, []));
        Assert.True(File.Exists(Path.Combine(outputPath, "manifest.json")));
    }

    private static DocumentationEmissionEntry Entry(string id, DocumentationFormat format, string content)
        => new(id, DocumentationComment.Create(format, content));

    public void Dispose()
    {
        if (Directory.Exists(_root)) Directory.Delete(_root, recursive: true);
    }
}
