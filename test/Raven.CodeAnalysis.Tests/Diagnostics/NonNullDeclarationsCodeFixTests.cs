using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public class NonNullDeclarationsCodeFixTests : CodeFixTestBase
{
    [Fact]
    public void AppliesCodeFix_RewritesNullableTypeToOption()
    {
        var code = """
func Test() {
    var value: int? = null
}
""";

        var fixedCode = """
func Test() {
    var value: Optional<int> = null
}
""";

        var verifier = CreateCodeFixVerifier<NonNullDeclarationsAnalyzer, PreferOptionOverNullableCodeFixProvider>(
            code,
            fixedCode,
            [new DiagnosticResult(NonNullDeclarationsAnalyzer.DiagnosticId).WithAnySpan()]);

        verifier.Verify();
    }

    [Fact]
    public void RegistersRewriteToUseOptionFix_ForSimpleNullableFlow()
    {
        var code = """
func Test() {
    let text: string? = GetName()
    if text != null {
        Console.WriteLine(text)
    }
}
""";

        var fixes = GetAvailableCodeFixes(code);

        Assert.Contains(fixes, fix => fix.Action.Title == "Use 'Optional<string>'");
        Assert.Contains(fixes, fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");
    }

    [Fact]
    public void DoesNotRegisterFix_ForInferredNullableFlow()
    {
        var code = """
import System.*

func Test() {
    let text = Console.ReadLine()
    if text != null {
        Console.WriteLine(text)
    }
}
""";

        var fixes = GetAvailableCodeFixes(code);

        Assert.DoesNotContain(fixes, fix => fix.Action.Title == "Use 'Optional<string>'");
        Assert.DoesNotContain(fixes, fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_ForSimpleNullableFlow()
    {
        var code = """
func Test() {
    let text: string? = GetName()
    if text != null {
        Console.WriteLine(text)
    }
}
""";

        var expected = """
func Test() {
    let maybeText: Optional<string> = GetName()
    if maybeText is .Some(let text) {
        Console.WriteLine(text)
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void DoesNotApplyRewriteToUseOptionFix_ForInferredNullableFlow()
    {
        var code = """
import System.*

func Test() {
    let text = Console.ReadLine()
    if text != null {
        Console.WriteLine(text)
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(0, result.AppliedFixCount);
        Assert.Empty(result.AppliedFixes);
        Assert.Equal(Normalize(code), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void DoesNotRegisterRewriteToUseOptionFix_WhenLocalEscapesIfFlow()
    {
        var code = """
func Test() {
    let text: string? = GetName()
    if text != null {
        Console.WriteLine(text)
    }

    Console.WriteLine(text)
}
""";

        var fixes = GetAvailableCodeFixes(code);

        Assert.DoesNotContain(fixes, fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_WithElseBranch_PreservesIfElse()
    {
        var code = """
func Test() {
    let text: string? = GetName()
    if text != null {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var expected = """
func Test() {
    let maybeText: Optional<string> = GetName()
    if maybeText is .Some(let text) {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("missing")
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_WithTypePattern_AsSomePattern()
    {
        var code = """
func Test() {
    let value: object? = GetValue()
    if value is string text {
        Console.WriteLine(text)
    }
}
""";

        var expected = """
func Test() {
    let maybeValue: Optional<object> = GetValue()
    if maybeValue is .Some(string text) {
        Console.WriteLine(text)
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_WithTypePatternElse_PreservesIfElse()
    {
        var code = """
func Test() {
    let value: object? = GetValue()
    if value is string text {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("other")
    }
}
""";

        var expected = """
func Test() {
    let maybeValue: Optional<object> = GetValue()
    if maybeValue is .Some(string text) {
        Console.WriteLine(text)
    } else {
        Console.WriteLine("other")
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_WithReturningElseFlow_PreservesIfElse()
    {
        var code = """
func Test() -> string {
    let text: string? = GetName()
    if text != null {
        return text
    } else {
        return "missing"
    }
}
""";

        var expected = """
func Test() -> string {
    let maybeText: Optional<string> = GetName()
    if maybeText is .Some(let text) {
        return text
    } else {
        return "missing"
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_WithSameTargetAssignments_PreservesIfElse()
    {
        var code = """
func Test() -> string {
    let text: string? = GetName()
    var result = ""
    if text != null {
        result = text
    } else {
        result = "missing"
    }

    return result
}
""";

        var expected = """
func Test() -> string {
    let maybeText: Optional<string> = GetName()
    var result = ""
    if maybeText is .Some(let text) {
        result = text
    } else {
        result = "missing"
    }

    return result
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    [Fact]
    public void AppliesRewriteToUseOptionFix_ForIsNotNullFlow()
    {
        var code = """
func Test() {
    let text: string? = GetName()
    if text is not null {
        Console.WriteLine(text)
    }
}
""";

        var expected = """
func Test() {
    let maybeText: Optional<string> = GetName()
    if maybeText is .Some(let text) {
        Console.WriteLine(text)
    }
}
""";

        var result = GetCodeFixResult(
            code,
            fix => fix.Action.Title == "Rewrite nullable handling to Optional pattern matching");

        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Rewrite nullable handling to Optional pattern matching", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal(Normalize(expected), Normalize(result.UpdatedCode));
    }

    private static IReadOnlyList<CodeFix> GetAvailableCodeFixes(string code)
    {
        var (workspace, projectId, _) = CreateWorkspace(code);
        return workspace.GetCodeFixes(projectId, [new PreferOptionOverNullableCodeFixProvider()]);
    }

    private static TestCodeFixResult GetCodeFixResult(
        string code,
        Func<CodeFix, bool>? predicate = null)
    {
        var (workspace, projectId, documentId) = CreateWorkspace(code);

        var applyResult = workspace.ApplyCodeFixes(
            projectId,
            [new PreferOptionOverNullableCodeFixProvider()],
            predicate: predicate);

        workspace.TryApplyChanges(applyResult.Solution);
        var updatedDocument = workspace.CurrentSolution.GetDocument(documentId)!;
        var updatedCode = updatedDocument.GetTextAsync().GetAwaiter().GetResult().ToString();

        return new TestCodeFixResult(updatedCode, applyResult.AppliedFixCount, applyResult.AppliedFixes);
    }

    private static string Normalize(string code)
        => code.Replace("\r\n", "\n", StringComparison.Ordinal).Trim();

    private static (RavenWorkspace Workspace, ProjectId ProjectId, DocumentId DocumentId) CreateWorkspace(string code)
    {
        var workspace = RavenWorkspace.Create(targetFramework: TestTargetFramework.Default);
        var projectId = workspace.AddProject("Test");
        var documentId = DocumentId.CreateNew(projectId);
        var solution = workspace.CurrentSolution.AddDocument(documentId, "test.rvn", SourceText.From(code));
        workspace.TryApplyChanges(solution);

        var project = workspace.CurrentSolution.GetProject(projectId)!;
        if (project.CompilationOptions is { } compilationOptions)
            project = project.WithCompilationOptions(compilationOptions.WithEnableSuggestions(true));

        project = project.AddAnalyzerReference(new AnalyzerReference(new NonNullDeclarationsAnalyzer()));
        foreach (var reference in ReferenceAssemblies.Default)
            project = project.AddMetadataReference(reference);

        workspace.TryApplyChanges(project.Solution);
        return (workspace, projectId, documentId);
    }

    private sealed record TestCodeFixResult(
        string UpdatedCode,
        int AppliedFixCount,
        IReadOnlyList<CodeFix> AppliedFixes);
}
