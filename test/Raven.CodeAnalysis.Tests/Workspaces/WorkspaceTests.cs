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
    public void GetRefactorings_ReturnsRegisteredContextActions()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From("func Main() -> () { }"));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new TestRefactoringProvider()],
            new TextSpan(0, 4));

        var refactoring = Assert.Single(refactorings);
        Assert.Equal(documentId, refactoring.DocumentId);
        Assert.Equal("Test refactoring", refactoring.Action.Title);
        Assert.Equal(new TextSpan(0, 4), refactoring.Span);
    }

    [Fact]
    public void GetRefactorings_IgnoresProviderFailures()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From("func Main() -> () { }"));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ThrowingRefactoringProvider(), new TestRefactoringProvider()],
            new TextSpan(0, 4));

        var refactoring = Assert.Single(refactorings);
        Assert.Equal("Test refactoring", refactoring.Action.Title);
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

    [Fact]
    public async Task GetRefactorings_ConvertIfElseToMatchProvider_RewritesPatternIfElse()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(maybeText: Optional<string>) {
    if maybeText is Some(let text) {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.IndexOf("if", StringComparison.Ordinal), 0));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal(
            """
func Test(maybeText: Optional<string>) {
    match maybeText {
        Some(let text) => {
            Console.WriteLine(text)
        }
        _ => {
            Console.WriteLine("missing")
        }
    }

}
""",
            updatedText.ToString());
    }

    [Fact]
    public async Task GetRefactorings_ConvertIfElseToMatchProvider_RewritesIfPatternStatement()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(person: Person) {
    if let Person(id, name) = person {
        Console.WriteLine(name)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.IndexOf("if", StringComparison.Ordinal), 0));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal(
            """
func Test(person: Person) {
    match person {
        let Person(id, name) => {
            Console.WriteLine(name)
        }
        _ => {
            Console.WriteLine("missing")
        }
    }

}
""",
            updatedText.ToString());
    }

    [Fact]
    public async Task GetRefactorings_ConvertIfElseToMatchProvider_RewritesIfPatternStatement_WithCatchAllFallback()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(maybeText: Optional<string>) {
    if let Some(text) = maybeText {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.IndexOf("if", StringComparison.Ordinal), 0));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal(
            """
func Test(maybeText: Optional<string>) {
    match maybeText {
        let Some(text) => {
            Console.WriteLine(text)
        }
        _ => {
            Console.WriteLine("missing")
        }
    }

}
""",
            updatedText.ToString());
    }

    [Fact]
    public async Task GetRefactorings_ConvertIfElseToMatchProvider_RewritesResultPatternIfElse_WithCatchAllFallback()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(result: Result<string, string>) {
    if result is Ok(let text) {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.IndexOf("if", StringComparison.Ordinal), 0));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal(
            """
func Test(result: Result<string, string>) {
    match result {
        Ok(let text) => {
            Console.WriteLine(text)
        }
        _ => {
            Console.WriteLine("missing")
        }
    }

}
""",
            updatedText.ToString());
    }

    [Fact]
    public async Task GetRefactorings_ConvertIfElseToMatchProvider_RewritesResultIfPatternStatement_WithCatchAllFallback()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(result: Result<string, string>) {
    if let Ok(text) = result {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.IndexOf("if", StringComparison.Ordinal), 0));

        var refactoring = Assert.Single(refactorings);
        var updated = refactoring.Action.GetChangedSolution(workspace.CurrentSolution);
        var updatedText = await updated.GetDocument(documentId)!.GetTextAsync();

        Assert.Equal(
            """
func Test(result: Result<string, string>) {
    match result {
        let Ok(text) => {
            Console.WriteLine(text)
        }
        _ => {
            Console.WriteLine("missing")
        }
    }

}
""",
            updatedText.ToString());
    }

    [Fact]
    public void GetRefactorings_ConvertIfElseToMatchProvider_IsAvailableFromIfHeader()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var code = """
func Test(maybeText: Optional<string>) {
    if maybeText is Some(let text) {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Main.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var refactorings = workspace.GetRefactorings(
            documentId,
            [new ConvertIfElseToMatchRefactoringProvider()],
            new TextSpan(code.LastIndexOf("maybeText", StringComparison.Ordinal), 0));

        Assert.Contains(refactorings, refactoring => refactoring.Action.Title == "Convert if/else to match");
    }

    private sealed class TestRefactoringProvider : CodeRefactoringProvider
    {
        public override void RegisterRefactorings(CodeRefactoringContext context)
        {
            context.RegisterRefactoring(CodeAction.Create("Test refactoring", static (solution, _) => solution));
        }
    }

    private sealed class ThrowingRefactoringProvider : CodeRefactoringProvider
    {
        public override void RegisterRefactorings(CodeRefactoringContext context)
        {
            throw new NotSupportedException("boom");
        }
    }
}
