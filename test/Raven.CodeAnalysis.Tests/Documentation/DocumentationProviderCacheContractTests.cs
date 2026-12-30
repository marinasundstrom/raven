using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationProviderCacheContractTests : IDisposable
{
    private readonly string _directory = Path.Combine(Path.GetTempPath(), "RavenDocsCache_" + Guid.NewGuid().ToString("N"));
    private string AssemblyPath => Path.Combine(_directory, "Library.dll");
    private string XmlPath => Path.ChangeExtension(AssemblyPath, ".xml");
    private string DocsRoot => Path.Combine(_directory, "Library.docs");
    private string ManifestPath => Path.Combine(DocsRoot, "manifest.json");

    public DocumentationProviderCacheContractTests()
    {
        Directory.CreateDirectory(_directory);
        File.WriteAllBytes(AssemblyPath, [1]);
    }

    public void Dispose() => Directory.Delete(_directory, recursive: true);

    private void Markdown(string body)
    {
        var directory = Path.Combine(DocsRoot, "symbols", "T");
        Directory.CreateDirectory(directory);
        File.WriteAllText(ManifestPath, "{}");
        File.WriteAllText(Path.Combine(directory, DocumentationCommentIdBuilder.GetMarkdownPathHash("T:Example") + ".md"), body);
    }

    private void ReplaceMarkdownBody(string body)
        => File.WriteAllText(Path.Combine(DocsRoot, "symbols", "T", DocumentationCommentIdBuilder.GetMarkdownPathHash("T:Example") + ".md"), body);

    private void Xml(string body)
        => File.WriteAllText(XmlPath, "<doc><members><member name='T:Example'><summary>" + body + "</summary></member></members></doc>");

    private DocumentationComment? Read() => ExternalDocumentationProvider.GetDocumentationComment(AssemblyPath, "T:Example");

    [Fact]
    public void MissingDocumentationDoesNotResolveFallback()
    {
        Assert.Null(ExternalDocumentationProvider.GetDocumentationComment(AssemblyPath, "T:Missing",
            () => throw new InvalidOperationException("Fallback should remain lazy")));
    }

    [Fact]
    public void LogicalDocumentationPrecedesLazyPhysicalFallback()
    {
        Xml("Physical");
        Assert.Contains("Physical", ExternalDocumentationProvider.GetDocumentationComment(AssemblyPath, "T:Example",
            () => throw new InvalidOperationException("Fallback should remain lazy"))!.Content);
        var count = 0;
        var fallback = ExternalDocumentationProvider.GetDocumentationComment(AssemblyPath, "T:Logical", () =>
        {
            count++;
            return "T:Example";
        });
        Assert.Contains("Physical", fallback!.Content);
        Assert.Equal(1, count);
        Assert.Null(ExternalDocumentationProvider.GetDocumentationComment(AssemblyPath, "T:Absent", () => null));
    }

    [Fact]
    public void XmlAppearanceReplacementAndRemovalInvalidateCachedSets()
    {
        Assert.Null(Read());
        Xml("First");
        Assert.Contains("First", Read()!.Content);
        Xml("Replacement with a different length");
        Assert.Contains("Replacement with a different length", Read()!.Content);
        File.Delete(XmlPath);
        Assert.Null(Read());
    }

    [Fact]
    public void XmlTimestampInvalidatesSameLengthContent()
    {
        Xml("First");
        Assert.Contains("First", Read()!.Content);
        var timestamp = File.GetLastWriteTimeUtc(XmlPath);
        Xml("Other");
        File.SetLastWriteTimeUtc(XmlPath, timestamp.AddMinutes(1));
        Assert.Contains("Other", Read()!.Content);
    }

    [Fact]
    public void ManifestAppearanceTakesPrecedenceOverCachedXml()
    {
        Xml("XML");
        Assert.Equal(DocumentationFormat.Xml, Read()!.Format);
        Markdown("Markdown");
        Assert.Equal(DocumentationFormat.Markdown, Read()!.Format);
        Assert.Equal("Markdown", Read()!.Body);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AssemblyOrManifestChangesReloadMarkdown(bool changeAssembly)
    {
        Markdown("First");
        var first = Read();
        Assert.Equal("First", first!.Body);
        ReplaceMarkdownBody("Replacement");
        if (changeAssembly)
            File.WriteAllBytes(AssemblyPath, [1, 2]);
        else
            File.WriteAllText(ManifestPath, "{} ");
        var replacement = Read();
        Assert.NotSame(first, replacement);
        Assert.Equal("Replacement", replacement!.Body);
    }

    [Fact]
    public void StableFingerprintsPreserveCachedCommentIdentityAcrossParallelReads()
    {
        Markdown("Stable");
        var first = Read();
        Parallel.For(0, 16, _ => Assert.Same(first, Read()));
    }
}
