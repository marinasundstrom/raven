using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ProjectSourceContractTests
{
    private static readonly string Root = Path.GetFullPath("workspace");

    [Theory]
    [InlineData("main.rvn", true)]
    [InlineData("lib/x.RAV", false)]
    [InlineData("..hidden.rvn", true)]
    [InlineData("..hidden/src.rvn", false)]
    [InlineData("src/.cache/x.rvn", false)]
    [InlineData("src/.a.rvn", true)]
    [InlineData("other/bin2/x.RVN", true)]
    [InlineData("other/Bin/x.rvn", false)]
    [InlineData("OBJ/x.rvn", false)]
    [InlineData("../other/x.rvn", false)]
    [InlineData("nested/../../x.rvn", false)]
    [InlineData("main.rvnproj", false)]
    [InlineData("main.cs", false)]
    public void ChecksDirectorySegments(string relative, bool expected) =>
        Assert.Equal(expected, RavenProjectConventions.Default.IsImplicitSourceFile(Root, Path.Combine(Root, relative)));

    [Theory]
    [InlineData(null, "Debug")]
    [InlineData("  ", "Debug")]
    [InlineData(" Release ", "Release")]
    [InlineData("A/B", "AB")]
    [InlineData("/", "Debug")]
    [InlineData(".", "Debug")]
    [InlineData("..", "Debug")]
    [InlineData("./.", "Debug")]
    public void GeneratedSourcesStayUnderIntermediateDirectory(string? configuration, string expected)
    {
        var conventions = RavenProjectConventions.Default;
        Assert.Equal(expected, conventions.NormalizeConfiguration(configuration));
        Assert.Equal(Path.Combine(Root, "obj", expected, "raven", "generated"),
            conventions.GetGeneratedSourceDirectory(Root, configuration));
    }

    [Fact]
    public void GeneratedNamesUseCurrentExtension()
    {
        Assert.Equal("App.Prelude.g.rvn", RavenProjectConventions.Default.GetPreludeFileName("App"));
        Assert.Equal("App.TargetFrameworkAttribute.g.rvn", RavenProjectConventions.Default.GetTargetFrameworkAttributeFileName("App"));
    }

    [Theory]
    [InlineData("a.rvn", null, true)]
    [InlineData("a.RaV", null, true)]
    [InlineData("a.rvn", "a.txt", false)]
    [InlineData("a.txt", "a.RVN", true)]
    [InlineData("a.rvnproj", null, false)]
    public void FilePathOverridesDocumentName(string name, string? path, bool supported)
    {
        var provider = new SyntaxTreeProvider();
        Assert.Equal(supported, provider.SupportsSyntaxTree(name, path));
        Assert.Equal(supported, provider.SupportsSemanticModel(name, path));
        var tree = provider.TryParse(name, SourceText.From("let x = 1"), path);
        if (!supported)
        {
            Assert.Null(tree);
            return;
        }
        Assert.Equal(path ?? name, tree!.FilePath);
        Assert.Equal("let x = 1", tree.GetText().ToString());
    }

    [Fact]
    public void ParseOptionsOverrideOnlyForOneRequest()
    {
        var provider = new SyntaxTreeProvider { ParseOptions = new ParseOptions { EnableCharKeyword = false } };
        var text = SourceText.From("let x = 1");
        Assert.True(provider.TryParse("test.rvn", text, parseOptions: new ParseOptions())!.Options.EnableCharKeyword);
        Assert.False(provider.TryParse("test.rvn", text)!.Options.EnableCharKeyword);
    }

    private sealed class CustomProvider : SyntaxTreeProvider
    {
        public override bool SupportsSyntaxTree(string name, string? filePath = null) => name == "custom";
    }

    [Fact]
    public void ParsingAndSemanticSupportRespectOverrides()
    {
        SyntaxTreeProvider provider = new CustomProvider();
        Assert.True(provider.SupportsSemanticModel("custom"));
        Assert.NotNull(provider.TryParse("custom", SourceText.From("")));
        Assert.Null(provider.TryParse("a.rvn", SourceText.From("")));
    }
}
