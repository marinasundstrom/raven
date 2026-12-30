using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class NonNullDeclarationActionTests
{
    private const string Rewrite = nameof(PreferOptionOverNullableCodeFixProvider) + ".RewriteNullableHandling";

    [Theory]
    [InlineData("text != null")]
    [InlineData("null != (text)")]
    [InlineData("text is not null")]
    [InlineData("(text != null)")]
    public void WrapsTheGuardAndPreservesSurroundingText(string guard)
    {
        const string prefix = "func Read() {\r\n    let ";
        const string middle = " = GetName() // keep\r\n    var result = 0\r\n    if ";
        const string suffix = " {\r\n        Print(text)\r\n    } else {\r\n        Print(0)\r\n    }\r\n}";
        var (document, actions) = Actions(prefix + "text: string?" + middle + guard + suffix);
        var type = Assert.Single(actions, action => action.Title == "Use 'Optional<string>'");
        var rewrite = Assert.Single(actions, action => action.EquivalenceKey == Rewrite);
        AssertEdit(document, type, prefix + "text: Optional<string>" + middle + guard + suffix);
        AssertEdit(document, rewrite, prefix + "maybeText: Optional<string>" + middle + "maybeText is .Some(let text)" + suffix);
    }

    [Theory]
    [InlineData("text != null", "text")]
    [InlineData("text is string name", "name")]
    public void BindsWithoutImportingOptionalCases(string condition, string binding)
    {
        const string optional = "namespace Library\nunion Optional<T> {\n    case Some(T)\n    case None\n}";
        var source = "import Library.*\nfunc Read() -> int {\n    let text: string? = default\n    if " + condition +
            " { return " + binding + ".Length }\n    return 0\n}";
        var (document, actions) = Actions(source);
        var action = Assert.Single(actions, a => a.EquivalenceKey == Rewrite);
        var changed = action.GetChangedSolution(document.Solution).GetDocument(document.Id)!;
        var updated = Compilation.Create("Updated", [SyntaxTree.ParseText(optional), changed.SyntaxTree!],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(updated.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void PreservesTypePatternAndBinding()
    {
        const string source = "func Read() {\n    let text: string? = GetName()\n    if text is string name { Print(name) }\n}";
        var (document, actions) = Actions(source);
        AssertEdit(document, Assert.Single(actions, a => a.EquivalenceKey == Rewrite),
            "func Read() {\n    let maybeText: Optional<string> = GetName()\n    if maybeText is .Some(string name) { Print(name) }\n}");
    }

    [Theory]
    [InlineData("if text is string name { Print(text) }")]
    [InlineData("if text != null { Print(text) } else { Print(text) }")]
    [InlineData("if text != null { Print(text) }\n    Print(text)")]
    [InlineData("let maybeText = 1\n    if text != null { Print(text) }")]
    [InlineData("if text /* keep */ != null { Print(text) }")]
    [InlineData("if text != null { Print(maybeText) }")]
    [InlineData("if text == null { Print(0) }")]
    public void AvoidsUnsafeRenamesOrDroppedComments(string body)
    {
        var (_, actions) = Actions("func Read() {\n    let text: string? = GetName()\n    " + body + "\n}");
        Assert.Equal("Use 'Optional<string>'", Assert.Single(actions).Title);
    }

    [Fact]
    public void DoesNotChangeWritableLocalToImmutablePattern()
    {
        var (_, actions) = Actions("func Read() {\n    var text: string? = GetName()\n    if text != null { text = null }\n}");
        Assert.Equal("Use 'Optional<string>'", Assert.Single(actions).Title);
    }

    [Fact]
    public void RetainsEscapedIdentifierInBinding()
    {
        const string source = "func Read() {\n    let @class: string? = GetName()\n    if @class != null { Print(@class) }\n}";
        var (document, actions) = Actions(source);
        AssertEdit(document, Assert.Single(actions, a => a.EquivalenceKey == Rewrite),
            "func Read() {\n    let maybeClass: Optional<string> = GetName()\n    if maybeClass is .Some(let @class) { Print(@class) }\n}");
    }

    [Fact]
    public void ObsoleteGuardActionDoesNotOverwriteLaterEdits()
    {
        var (document, actions) = Actions("func Read() {\n    let text: string? = GetName()\n    if text != null { Print(text) }\n}");
        Assert.Equal(2, actions.Length);
        var edited = document.Solution.WithDocumentText(document.Id, SourceText.From("class Changed {}"));
        Assert.All(actions, action => Assert.Same(edited, action.GetChangedSolution(edited)));
    }

    private static (Document, CodeAction[]) Actions(string source)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMetadataReference(MetadataReference.CreateFromFile(typeof(object).Assembly.Location))
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var compilation = document.GetSemanticModelAsync().GetAwaiter().GetResult()!.Compilation;
        var result = new NonNullDeclarationsAnalyzer().AnalyzeWithResult(compilation, document.SyntaxTree!, default);
        Assert.True(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        var fixes = workspace.GetCodeFixes(document.Project.Id, [new PreferOptionOverNullableCodeFixProvider()], [diagnostic]);
        return (document, fixes.Select(fix => fix.Action).ToArray());
    }

    private static void AssertEdit(Document document, CodeAction action, string expected)
    {
        var changed = action.GetChangedSolution(document.Solution).GetDocument(document.Id)!;
        Assert.Equal(expected, changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
