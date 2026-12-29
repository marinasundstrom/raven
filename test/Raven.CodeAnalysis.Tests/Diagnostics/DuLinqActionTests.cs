using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "DotNet")]
public sealed class DuLinqActionTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("First()", "FirstOrError(() => \"TODO: provide error\")")]
    [InlineData("SingleOrDefault()", "SingleOrNone()")]
    [InlineData("ElementAt(0)", "ElementAtOrError(0, () => \"TODO: provide error\")")]
    [InlineData("ElementAt(0,)", "ElementAtOrError(0, () => \"TODO: provide error\")")]
    [InlineData("ElementAt(0 /* index */)", "ElementAtOrError(0 /* index */, () => \"TODO: provide error\")")]
    public void DotNetPreservesArgumentsAndInsertsOnlyOneSeparator(string call, string expected)
    {
        const string prefix = "import System.Linq.*\nfunc Read(xs: int[]) => xs.";
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("P").Projects.Single();
        var document = project.AddDocument("Main.rvn", SourceText.From(prefix + call));
        workspace.OpenSolution(document.Solution);
        var tree = document.SyntaxTree!;
        var compilation = Compilation.Create("Preference", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new PreferDuLinqExtensionsAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        var fix = Assert.Single(workspace.GetCodeFixes(project.Id, [new PreferDuLinqExtensionsCodeFixProvider()], [diagnostic]));
        var changed = fix.Action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
        Assert.Equal(prefix + expected, changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
