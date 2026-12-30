using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SelectionRefactoringTests
{
    [Fact]
    public void NestedPatternSelectsTheInnermostIfAndPreservesLineEndings()
    {
        const string source = "func F(a: int?, b: int?) {\r\n    if let x: int = a {\r\n        if b is int y { Foo() } else { Bar() }\r\n    } else { Baz() }\r\n}";
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("P").Projects.Single().AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        var position = source.IndexOf("if b", StringComparison.Ordinal);
        var item = Assert.Single(workspace.GetRefactorings(doc.Id, [new ConvertIfElseToMatchRefactoringProvider()], new TextSpan(position, 0)));
        var text = item.Action.GetChangedSolution(doc.Solution).GetDocument(doc.Id)!.Text.ToString();
        Assert.Contains("if let x: int = a", text);
        Assert.Contains("match b {\r\n", text);
        Assert.DoesNotContain("\n", text.Replace("\r\n", ""));
    }

    [Fact]
    public void PreCanceledSelectionDoesNotInvokeProviders()
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("P").Projects.Single().AddDocument("a.rvn", SourceText.From("1"));
        workspace.OpenSolution(doc.Solution);
        var provider = new CountingProvider();
        Assert.Throws<OperationCanceledException>(() => workspace.GetRefactorings(doc.Id, [provider], default, new CancellationToken(true)));
        Assert.Equal(0, provider.Calls);
    }

    [Theory]
    [InlineData("a.rvn", "")]
    [InlineData("a.txt", "if x is int y { Foo() } else { Bar() }")]
    [InlineData("a.rvn", "if x is int y { Foo() }")]
    public void NoRefactoringWithoutACompletePatternSelection(string file, string source)
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("P").Projects.Single().AddDocument(file, SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        Assert.Empty(workspace.GetRefactorings(doc.Id, [new ConvertIfElseToMatchRefactoringProvider()], default));
    }

    private sealed class CountingProvider : CodeRefactoringProvider
    {
        public int Calls { get; private set; }

        public override void RegisterRefactorings(CodeRefactoringContext context) => Calls++;
    }
}

public partial class WorkspaceTest
{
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
