using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SyntaxCodeFixContractTests
{
    [Theory]
    [InlineData(typeof(VarCanBeLetCodeFixProvider), "var value = 42", "value", "let value = 42")]
    [InlineData(typeof(RedundantAccessorDeclarationCodeFixProvider), "class C { val Name: string { get; } }", "{ get; }", "class C { val Name: string }")]
    [InlineData(typeof(SingleStatementBlockBodyCodeFixProvider), "func F() -> int { return 1 }", "F", "func F() -> int => 1")]
    public void FixEditsOnlyTheSelectedDeclaration(Type type, string source, string anchor, string expected)
    {
        var provider = (CodeFixProvider)Activator.CreateInstance(type)!;
        var document = new Solution(HostServices.Default).AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From(source));
        var rule = DiagnosticDescriptor.Create(Assert.Single(provider.FixableDiagnosticIds), "Test", null, "", "Replace", "Test", DiagnosticSeverity.Warning);
        var span = new TextSpan(source.IndexOf(anchor, StringComparison.Ordinal), anchor.Length);
        var diagnostic = Diagnostic.Create(rule, Location.Create(document.SyntaxTree!, span));
        var actions = new List<CodeAction>();
        provider.RegisterCodeFixes(new CodeFixContext(document, diagnostic, default, actions.Add, default));
        var action = Assert.Single(actions);
        Assert.Same(WellKnownFixAllProviders.BatchFixer, provider.GetFixAllProvider());
        Assert.Equal(type.Name, action.EquivalenceKey);
        Assert.Equal(expected, action.GetChangedSolution(document.Solution).GetDocument(document.Id)!.Text.ToString());
    }

    [Theory]
    [InlineData(typeof(SingleStatementBlockBodyRefactoringProvider), "class C { func F() {\n    func G() -> int { return 1 }\n    G()\n} }", "return", "class C { func F() {\n    func G() -> int => 1\n    G()\n} }")]
    [InlineData(typeof(RedundantAccessorDeclarationRefactoringProvider), "class C { val Name: string { get; } }", "get", "class C { val Name: string }")]
    [InlineData(typeof(RedundantAccessorDeclarationRefactoringProvider), "class C { var self[index: int]: int { get; set; } }", "set", "class C { var self[index: int]: int }")]
    public void SelectionRewritesTheNearestDeclaration(Type type, string source, string anchor, string expected)
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("P").Projects.Single().AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        var provider = (CodeRefactoringProvider)Activator.CreateInstance(type)!;
        var span = new TextSpan(source.IndexOf(anchor, StringComparison.Ordinal), anchor.Length);
        var item = Assert.Single(workspace.GetRefactorings(doc.Id, [provider], span));
        Assert.Equal(expected, item.Action.GetChangedSolution(doc.Solution).GetDocument(doc.Id)!.Text.ToString());
    }
}

public partial class WorkspaceTest
{
    [Fact]
    public async Task GetRefactorings_SingleStatementBlockProvider_RewritesSelectedDeclaration()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = "func Value() -> int { return 1 }";
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new SingleStatementBlockBodyRefactoringProvider()],
            new TextSpan(code.IndexOf("return", StringComparison.Ordinal), 6));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal("func Value() -> int => 1", updatedText.ToString());
    }

    [Fact]
    public void GetRefactorings_SingleStatementBlockProvider_IsAvailableFromDeclarationHeader()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = "func Value() -> int {\n    return 1\n}";
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new SingleStatementBlockBodyRefactoringProvider()],
            new TextSpan(code.IndexOf("Value", StringComparison.Ordinal), 0));

        Assert.Contains(refactorings, refactoring => refactoring.Action.Title == "Convert to expression body");
    }
}
