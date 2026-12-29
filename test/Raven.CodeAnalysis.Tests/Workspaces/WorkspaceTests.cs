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
    public void GetCompilation_ReferencedProjectChange_RebuildsDependentCompilation()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var libId = ProjectId.CreateNew(solution.Id);
        var appId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(libId, "Lib");
        solution = solution.AddProject(appId, "App");

        var libDocumentId = DocumentId.CreateNew(libId);
        solution = solution.AddDocument(
            libDocumentId,
            "Api.rvn",
            SourceText.From("public class Api { public static func Before() { } }"));
        var appDocumentId = DocumentId.CreateNew(appId);
        solution = solution.AddDocument(
            appDocumentId,
            "App.rvn",
            SourceText.From("func Use() { Api.Before() }"));
        solution = solution.AddProjectReference(appId, new ProjectReference(libId));
        workspace.TryApplyChanges(solution);

        var initialAppCompilation = workspace.GetCompilation(appId);
        var initialReference = Assert.Single(initialAppCompilation.References.OfType<CompilationReference>());
        Assert.Single(initialReference.Compilation.GetTypeByMetadataName("Api")!.GetMembers("Before"));
        Assert.DoesNotContain(workspace.GetDiagnostics(appId), diagnostic => diagnostic.Id == "RAV0117");

        var updatedSolution = workspace.CurrentSolution.WithDocumentText(
            libDocumentId,
            SourceText.From("public class Api { public static func After() { } }"));
        workspace.TryApplyChanges(updatedSolution);

        var updatedAppCompilation = workspace.GetCompilation(appId);
        var updatedReference = Assert.Single(updatedAppCompilation.References.OfType<CompilationReference>());

        Assert.NotSame(initialAppCompilation, updatedAppCompilation);
        Assert.NotSame(initialReference.Compilation, updatedReference.Compilation);
        Assert.Empty(updatedReference.Compilation.GetTypeByMetadataName("Api")!.GetMembers("Before"));
        Assert.Single(updatedReference.Compilation.GetTypeByMetadataName("Api")!.GetMembers("After"));
        Assert.Contains(workspace.GetDiagnostics(appId), diagnostic => diagnostic.Id == "RAV0117");
    }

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
}
