using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class ReturnTypeActionTests
{
    [Theory]
    [InlineData("func Read() => 1")]
    [InlineData("func Read(value: int) { return 1 }")]
    [InlineData("class C { func Read() => 1 }")]
    [InlineData("class C { func Outer() { func Read() => 1\n return true } }")]
    [InlineData("class C { func Outer() { func Read() /* keep */ => 1\n return true } }")]
    public void AddsAnnotationOnlyToReportedDeclaration(string source)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var tree = document.SyntaxTree!;
        var compilation = Compilation.Create("Annotations", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new MissingReturnTypeAnnotationAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var name = source.IndexOf("Read", StringComparison.Ordinal);
        var diagnostic = Assert.Single(result.Diagnostics, d => d.Location.SourceSpan.Start == name);
        var provider = new MissingReturnTypeAnnotationCodeFixProvider();
        var action = Assert.Single(workspace.GetCodeFixes(document.Project.Id, [provider], [diagnostic])).Action;
        Assert.Equal(provider.GetType().Name, action.EquivalenceKey);
        var changed = action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
        Assert.Equal(source.Insert(source.IndexOf(')', name) + 1, " -> int"), changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
