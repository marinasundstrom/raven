using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

public partial class WorkspaceTest
{
    [Fact]
    public async Task GetRefactorings_ExpressionBodyProvider_RewritesSelectedDeclaration()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = "func Value() -> int => 1";
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ExpressionBodyToBlockBodyRefactoringProvider()],
            new TextSpan(code.IndexOf("=>", StringComparison.Ordinal), 2));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal("func Value() -> int {\n    return 1\n}", updatedText.ToString());
    }

    [Fact]
    public void GetRefactorings_ExpressionBodyProvider_IsAvailableFromDeclarationHeader()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = "func Value() -> int => 1";
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ExpressionBodyToBlockBodyRefactoringProvider()],
            new TextSpan(code.IndexOf("Value", StringComparison.Ordinal), 0));

        Assert.Contains(refactorings, refactoring => refactoring.Action.Title == "Convert to block body");
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("func Value() -> int => 42;", "42", "func Value() -> int {\n    return 42\n}")]
    [InlineData("func Work() -> () => Run()", "Work", "func Work() -> () {\n    Run()\n}")]
    [InlineData("class C {\r\n\tfunc F() -> int => 2\r\n}", "2", "class C {\r\n\tfunc F() -> int {\r\n\t    return 2\r\n\t}\r\n}")]
    [InlineData("class C { func F() {\n    func G() -> int => 3\n} }", "3", "class C { func F() {\n    func G() -> int {\n        return 3\n    }\n} }")]
    [InlineData("func F() -> int => /* preserve */ 2", "F", null)]
    public void ExpressionBodyActionsAgree(string source, string anchor, string? expected)
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("P").Projects.Single().AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        var span = new TextSpan(source.IndexOf(anchor, StringComparison.Ordinal), anchor.Length);
        var fixes = new List<CodeAction>();
        var provider = new ExpressionBodyToBlockBodyCodeFixProvider();
        var rule = DiagnosticDescriptor.Create(Assert.Single(provider.FixableDiagnosticIds), "Test", null, "", "Replace", "Test", DiagnosticSeverity.Warning);
        var diagnostic = Diagnostic.Create(rule, Location.Create(doc.SyntaxTree!, span));
        provider.RegisterCodeFixes(new CodeFixContext(doc, diagnostic, default, fixes.Add, default));
        var refactorings = workspace.GetRefactorings(doc.Id, [new ExpressionBodyToBlockBodyRefactoringProvider()], span);
        if (expected is null)
        {
            Assert.Empty(fixes);
            Assert.Empty(refactorings);
            return;
        }

        var fix = Assert.Single(fixes);
        Assert.Equal(nameof(ExpressionBodyToBlockBodyCodeFixProvider), fix.EquivalenceKey);
        Assert.Equal(expected, fix.GetChangedSolution(doc.Solution).GetDocument(doc.Id)!.Text.ToString());
        var refactoring = Assert.Single(refactorings);
        Assert.Equal(expected, refactoring.Action.GetChangedSolution(doc.Solution).GetDocument(doc.Id)!.Text.ToString());
    }
}
