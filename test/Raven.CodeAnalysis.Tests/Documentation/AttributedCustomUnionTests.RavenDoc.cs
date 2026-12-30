namespace Raven.CodeAnalysis.Semantics.Tests.Metadata;

public sealed partial class AttributedCustomUnionTests
{
    [Theory]
    [InlineData("struct", false)]
    [InlineData("class", false)]
    [InlineData("class", true)]
    [Trait("Profile", "documentation-e2e")]
    public void RavenDocPublishesTypedCasesAndConstructorLinks(string kind, bool includeOrdinaryConstructor)
    {
        var compilation = ImportChoice(kind, includeOrdinaryConstructor);
        var symbol = compilation.GetTypeByMetadataName("Independent.Choice");
        var site = Path.Combine(_directory.FullName, "site");
        DocumentationGenerator.ProcessAssembly(compilation, symbol!.ContainingAssembly, site);
        var html = File.ReadAllText(Path.Combine(site, "Independent/Choice/index.html"));
        Assert.Contains("symbol-icon--union", html);
        Assert.Contains($"union {kind} Choice", html);
        Assert.Contains("id=\"cases\"", html);
        Assert.Contains("case First", html);
        Assert.True(File.Exists(Path.Combine(site, "Independent/Choice/First/index.html")));
        Assert.True(File.Exists(Path.Combine(site, "Independent/First/index.html")));
        var ordinaryPage = File.ReadAllText(Path.Combine(site, "Independent/Ordinary/index.html"));
        Assert.Contains("symbol-icon--class", ordinaryPage);
        Assert.Contains("symbol-icon--class", html);
        Assert.DoesNotContain("symbol-icon--type", ordinaryPage);
        var xrefs = DocumentationGenerator.ExportXrefs(site);
        Assert.Equal("Independent/Choice/First/method__ctor.html", xrefs["M:Independent.Choice+First..ctor"]);
        // Overload xrefs share one destination. A visible ordinary constructor
        // (including the struct default constructor) owns a member-group page.
        var constructorTarget = kind == "struct" || includeOrdinaryConstructor
            ? "Independent/Choice/method__ctor.html"
            : "Independent/Choice/index.html";
        Assert.Equal(constructorTarget, xrefs["M:Independent.Choice..ctor"]);
        Assert.True(File.Exists(Path.Combine(site, constructorTarget)));
    }
}
