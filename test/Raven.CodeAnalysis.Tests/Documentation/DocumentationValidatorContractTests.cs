using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationValidatorContractTests
{
    [Theory]
    [InlineData(DocumentationFormat.Markdown, "Description", null)]
    [InlineData(DocumentationFormat.Markdown, "```\n/// code\n/// ```", null)]
    [InlineData(DocumentationFormat.Markdown, "```", "RAV4002")]
    [InlineData(DocumentationFormat.Markdown, "<unclosed>", null)]
    [InlineData(DocumentationFormat.Xml, "<summary>Text</summary>", null)]
    [InlineData(DocumentationFormat.Xml, "<summary>", "RAV4001")]
    [InlineData(DocumentationFormat.Xml, "```", null)]
    public void AttachedContentUsesTreeFormatAndFirstTriviaLocation(
        DocumentationFormat format, string content, string? expectedId)
    {
        var source = "/// " + content + "\nclass C {}";
        var tree = SyntaxTree.ParseText(source, new ParseOptions { DocumentationMode = true, DocumentationFormat = format });
        var bag = new DiagnosticBag();
        // Tree format wins over the fallback supplied by the caller.
        var fallback = new ParseOptions
        {
            DocumentationMode = true,
            DocumentationFormat = format == DocumentationFormat.Xml ? DocumentationFormat.Markdown : DocumentationFormat.Xml
        };
        DocumentationCommentValidator.Analyze(fallback, tree.GetRoot(), bag);
        if (expectedId is null)
        {
            Assert.Empty(bag.AsEnumerable());
            return;
        }
        var diagnostic = Assert.Single(bag.AsEnumerable());
        Assert.Equal(expectedId, diagnostic.Id);
        Assert.Same(tree, diagnostic.Location.SourceTree);
        Assert.Equal(0, diagnostic.Location.SourceSpan.Start);
        Assert.False(string.IsNullOrWhiteSpace(diagnostic.GetMessage()));
    }

    [Theory]
    [InlineData(true, 1)]
    [InlineData(false, 0)]
    public void DocumentationModeControlsOrphanDiagnostics(bool enabled, int expectedCount)
    {
        var tree = SyntaxTree.ParseText("/// Orphan", new ParseOptions { DocumentationMode = true });
        var bag = new DiagnosticBag();
        DocumentationCommentValidator.Analyze(new ParseOptions { DocumentationMode = enabled }, tree.GetRoot(), bag);
        var diagnostics = bag.AsEnumerable().ToArray();
        Assert.Equal(expectedCount, diagnostics.Length);
        Assert.All(diagnostics, diagnostic => Assert.Equal("RAV4000", diagnostic.Id));
    }

    [Fact]
    public void DisabledModeSkipsInvalidAttachedContent()
    {
        var tree = SyntaxTree.ParseText("/// ```\nclass C {}", new ParseOptions { DocumentationMode = true });
        var bag = new DiagnosticBag();
        DocumentationCommentValidator.Analyze(new ParseOptions { DocumentationMode = false }, tree.GetRoot(), bag);
        Assert.Empty(bag.AsEnumerable());
    }

    [Fact]
    public void OrdinaryCommentsAndValidAttachedDocumentationAreNotOrphans()
    {
        var tree = SyntaxTree.ParseText("// ordinary\n/// Class\nclass C {\n/// Field\nval X: int = 1\n}", new ParseOptions());
        var bag = new DiagnosticBag();
        DocumentationCommentValidator.Analyze(new ParseOptions(), tree.GetRoot(), bag);
        Assert.Empty(bag.AsEnumerable());
    }
}
