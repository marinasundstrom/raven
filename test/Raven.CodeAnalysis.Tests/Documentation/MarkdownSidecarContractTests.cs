using System.Globalization;
using System.Text.Json;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class MarkdownSidecarContractTests : IDisposable
{
    private readonly string _directory = Path.Combine(Path.GetTempPath(), "RavenMarkdownDocs_" + Guid.NewGuid().ToString("N"));
    private readonly CultureInfo _culture = CultureInfo.CurrentUICulture;
    private string AssemblyPath => Path.Combine(_directory, "Library.dll");
    private string DocsRoot => Path.Combine(_directory, "Library.docs");

    public MarkdownSidecarContractTests()
    {
        CultureInfo.CurrentUICulture = CultureInfo.InvariantCulture;
        Directory.CreateDirectory(DocsRoot);
    }

    public void Dispose()
    {
        CultureInfo.CurrentUICulture = _culture;
        Directory.Delete(_directory, recursive: true);
    }

    private void Manifest(string json = "{}") => File.WriteAllText(Path.Combine(DocsRoot, "manifest.json"), json);

    private void Member(string id, string body, string? locale = null)
    {
        var root = locale is null ? DocsRoot : Path.Combine(DocsRoot, locale);
        var directory = Path.Combine(root, "symbols", id[0].ToString());
        Directory.CreateDirectory(directory);
        File.WriteAllText(Path.Combine(directory, DocumentationCommentIdBuilder.GetMarkdownPathHash(id) + ".md"), body);
    }

    [Fact]
    public void EmptyFrontMatterWrittenByTheCompilerIsParsed()
    {
        var text = MarkdownDocumentationFrontMatter.Write("Body");
        var parsed = MarkdownDocumentationFrontMatter.Parse(text);
        Assert.Equal("\nBody", parsed.Body);
        Assert.Empty(parsed.FrontMatter);
    }

    [Fact]
    public void FrontMatterPreservesBodyAndUsesLastCaseInsensitiveKey()
    {
        var parsed = MarkdownDocumentationFrontMatter.Parse("---\r\n# comment\r\nxref: T:First\r\nXREF: T:Last\r\ninvalid\r\nempty: \r\n---\r\nBody: text\r\n");
        Assert.Equal("T:Last", parsed.FrontMatter["xref"]);
        Assert.Single(parsed.FrontMatter);
        Assert.Equal("Body: text\n", parsed.Body);
    }

    [Theory]
    [InlineData("")]
    [InlineData("Body")]
    [InlineData("---not a delimiter")]
    [InlineData("---\nxref: T:A")]
    public void IncompleteFrontMatterRemainsContent(string content)
    {
        var parsed = MarkdownDocumentationFrontMatter.Parse(content);
        Assert.Equal(content, parsed.Body);
        Assert.Empty(parsed.FrontMatter);
    }

    [Fact]
    public void PathHashUsesUtf8IdWithoutCategory()
    {
        const string expected = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
        Assert.Equal(expected, DocumentationCommentIdBuilder.GetMarkdownPathHash("T:abc"));
        Assert.Equal(expected, DocumentationCommentIdBuilder.GetMarkdownPathHash("M:abc"));
        Assert.NotEqual(expected, DocumentationCommentIdBuilder.GetMarkdownPathHash("T:Abc"));
    }

    [Fact]
    public void NonlocalizedReaderCachesCommentsAndDisposesManifest()
    {
        Manifest();
        Member("T:Example", MarkdownDocumentationFrontMatter.Write("Markdown", ("xref", "T:Example")));
        var reader = Assert.IsType<MarkdownDocumentationFile>(MarkdownDocumentationFile.TryLoad(AssemblyPath));
        using var exclusive = new FileStream(Path.Combine(DocsRoot, "manifest.json"), FileMode.Open, FileAccess.ReadWrite, FileShare.None);
        Assert.True(reader.TryGetMember("T:Example", out var first));
        Assert.Equal("Markdown", first!.Body.Trim());
        Assert.True(reader.TryGetMember("T:Example", out var second));
        Assert.Same(first, second);
        Assert.False(reader.TryGetMember("T:example", out var absent));
        Assert.Null(absent);
        Assert.False(reader.TryGetMember("invalid", out _));
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void LocaleFallbackUsesCultureParentDefaultThenInvariant(int firstAvailable)
    {
        CultureInfo.CurrentUICulture = CultureInfo.GetCultureInfo("sv-SE");
        var locales = new[] { "sv-SE", "sv", "en", "invariant" };
        Manifest(JsonSerializer.Serialize(new { formatVersion = 1, symbolsPath = "symbols", defaultLocale = "en", locales }));
        for (var i = firstAvailable; i < locales.Length; i++) Member("T:Example", locales[i], locales[i]);
        var reader = Assert.IsType<MarkdownDocumentationFile>(MarkdownDocumentationFile.TryLoad(AssemblyPath));
        Assert.True(reader.TryGetMember("T:Example", out var comment));
        Assert.Equal(locales[firstAvailable], comment!.Body);
    }

    [Theory]
    [InlineData("not json")]
    [InlineData("[]")]
    [InlineData("{\"formatVersion\":2}")]
    [InlineData("{\"symbolsPath\":\"\"}")]
    [InlineData("{\"locales\":[\"fr\"]}")]
    public void InvalidOrUnusableManifestsAreIgnored(string json)
    {
        Manifest(json);
        Assert.Null(MarkdownDocumentationFile.TryLoad(AssemblyPath));
    }

    [Fact]
    public void DocumentationSetPrefersMatchingMarkdownAndFallsBackToXml()
    {
        Manifest();
        Member("T:Preferred", "Markdown");
        Member("T:Fallback", MarkdownDocumentationFrontMatter.Write("Wrong", ("xref", "T:Other")));
        File.WriteAllText(Path.ChangeExtension(AssemblyPath, ".xml"), "<doc><members><member name='T:Preferred'><summary>XML</summary></member><member name='T:Fallback'><summary>Fallback</summary></member></members></doc>");
        var set = Assert.IsType<ExternalDocumentationSet>(ExternalDocumentationSet.TryLoad(AssemblyPath));
        Assert.Equal(DocumentationFormat.Markdown, set.GetDocumentationComment("T:Preferred")!.Format);
        var fallback = Assert.IsType<DocumentationComment>(set.GetDocumentationComment("T:Fallback"));
        Assert.Equal(DocumentationFormat.Xml, fallback.Format);
        Assert.Contains("Fallback", fallback.Content);
        Assert.Null(set.GetDocumentationComment("T:Absent"));
    }

    [Fact]
    public void MissingSidecarsReturnNoSet()
    {
        Assert.Null(MarkdownDocumentationFile.TryLoad(AssemblyPath));
        Assert.Null(ExternalDocumentationSet.TryLoad(AssemblyPath));
    }
}
