using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class RedundantAccessorContractTests
{
    [Theory]
    [InlineData("val X: int { get; }", "X")]
    [InlineData("var X: int { set; get; }", "X")]
    [InlineData("var self[i: int]: int { get; set; }", "indexer")]
    [InlineData("val self[i: int]: int { get; }", "indexer")]
    [InlineData("var X: int {\n get;\n set;\n } // keep", "X")]
    [InlineData("val X: int /* keep */ { get; }", "X")]
    public void ReportsOnlyTheRemovableSpan(string member, string name)
    {
        const string prefix = "class C { ";
        var diagnostic = Assert.Single(Analyze(prefix + member + "\n}"));
        Assert.Equal("RAV9020", diagnostic.Id);
        Assert.Equal(name, Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Equal(prefix.Length + member.IndexOf('{'), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(prefix.Length + member.IndexOf('}') + 1, diagnostic.Location.SourceSpan.End);
    }

    [Theory]
    [InlineData("val X: int { /* keep */ get; }")]
    [InlineData("var X: int { get; // keep\n set; }")]
    [InlineData("val self[i: int]: int { get; /* keep */ }")]
    [InlineData("val X: int { get; init; }")]
    [InlineData("var X: int { get; private set; }")]
    [InlineData("var X: int { get; get; }")]
    [InlineData("var X: int { set; set; }")]
    [InlineData("var X: int { get; }")]
    [InlineData("val X: int { get => 1 }")]
    [InlineData("val X: int { get { return 1 } }")]
    [InlineData("val X: int")]
    public void KeepsSignificantAccessorLists(string member) =>
        Assert.Empty(Analyze("class C { " + member + "\n}"));

    private static IEnumerable<Diagnostic> Analyze(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Accessors", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new RedundantAccessorDeclarationAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        return result.Diagnostics;
    }
}
