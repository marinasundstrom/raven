using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnusedPropertyActionTests
{
    [Theory]
    [InlineData("class C {\n    val Name: int = 0\n}", "class C {}")]
    [InlineData("struct C { val Name: int = 0 }", "struct C {}")]
    [InlineData("class C {\n    // keep\n    val Name: int = 0\n}", "class C {\n    // keep\n}")]
    [InlineData("class C {\n    // keep {\n    val Name: int = 0\n}", "class C {\n    // keep {\n}")]
    [InlineData("class C {\r\n    val Name: int = 0\r\n    // keep\r\n}", "class C {\r\n    // keep\r\n}")]
    [InlineData("class C {\n    val Name: int = 0 // keep\n}", "class C {\n    // keep\n}")]
    [InlineData("class C {\n    val Name: int = 0\n    func Next() {}\n}", "class C {\n    func Next() {}\n}")]
    [InlineData("class C {\n    func Prev() {}\n    val Name: int = 0\n}", "class C {\n    func Prev() {}\n}")]
    public void RemovesPropertyAndPreservesSurroundingText(string source, string expected)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var tree = document.SyntaxTree!;
        var compilation = Compilation.Create("Members", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.ConsoleApplication));
        var result = new UnusedPropertyAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        var provider = new UnusedPropertyCodeFixProvider();
        var action = Assert.Single(workspace.GetCodeFixes(document.Project.Id, [provider], [diagnostic])).Action;
        Assert.Equal(provider.GetType().Name, action.EquivalenceKey);
        var changed = action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
        Assert.Equal(expected, changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
