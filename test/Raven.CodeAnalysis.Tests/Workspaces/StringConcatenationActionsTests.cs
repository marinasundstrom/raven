using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public partial class WorkspaceTest
{
    [Fact]
    public async Task GetRefactorings_StringConcatenationProvider_RewritesSelectedExpression()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = "func Main() -> () {\n    let text = \"a\" + \"b\"\n}";
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new StringConcatenationRefactoringProvider()],
            new TextSpan(code.IndexOf("+", StringComparison.Ordinal), 1));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal("func Main() -> () {\n    let text = \"ab\"\n}", updatedText.ToString());
    }
    [Theory]
    [InlineData("greeting + \"!\"", "\"Hello!\"")]
    [InlineData("greeting + name", "\"Hello${name}\"")]
    [InlineData("1 + 2 + \"a\"", "\"${1 + 2}a\"")]
    [InlineData("\"{\\$x}\\n\" + name", "\"{\\$x}\\n${name}\"")]
    [InlineData("\"a\" + \"\\$x\"", "\"a\\$x\"")]
    [InlineData("\"a\" /* keep */ + \"b\"", null)]
    public void StringActions_ApplyTheSameSafeEditFromSelectionAndDiagnostic(string expression, string? expected)
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("P").Projects.Single();
        var source = "func F(name: string) {\n    const greeting = \"Hello\"\n    let text = " + expression + "\n}";
        var document = project.AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var selection = new TextSpan(source.LastIndexOf('+'), 1);
        var providers = BuiltInCodeRefactoringProviders.CreateDefault();
        var refactorings = workspace.GetRefactorings(document.Id,
            [Assert.Single(providers.OfType<StringConcatenationRefactoringProvider>())], selection);
        var result = new StringConcatenationAnalyzer().AnalyzeWithResult(
            workspace.GetCompilation(project.Id), document.SyntaxTree!, default);
        Assert.True(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        var fixes = workspace.GetCodeFixes(project.Id,
            [new MergeStringLiteralConcatenationCodeFixProvider(), new StringConcatenationToInterpolatedStringCodeFixProvider()],
            [diagnostic]);
        if (expected is null)
        {
            Assert.Empty(refactorings);
            Assert.Empty(fixes);
            return;
        }

        foreach (var action in new[] { Assert.Single(refactorings).Action, Assert.Single(fixes).Action })
        {
            var updated = action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
            Assert.Equal(source.Replace(expression, expected), updated.Text.ToString());
            Assert.Empty(updated.SyntaxTree!.GetDiagnostics());
        }
    }
}
