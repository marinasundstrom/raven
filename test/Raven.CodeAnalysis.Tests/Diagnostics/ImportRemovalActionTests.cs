using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class ImportRemovalActionTests
{
    [Theory]
    [InlineData("import A.* // keep\nclass C {}", "// keep\nclass C {}")]
    [InlineData("import A.*; import B.*\nclass C {}", "import B.*\nclass C {}")]
    [InlineData("namespace N { import A.* }", "namespace N { }")]
    [InlineData("namespace N {\r\n    import A.*\r\n    class C {}\r\n}", "namespace N {\r\n    class C {}\r\n}")]
    public void SingleEditKeepsOtherTextOnTheLine(string source, string expected)
    {
        var document = Create(source);
        var import = document.SyntaxTree!.GetRoot().DescendantNodes().OfType<ImportDirectiveSyntax>().First();
        var action = Assert.Single(Actions(document, [Unused(import)])).Action;
        Assert.Equal(nameof(RemoveRedundantImportCodeFixProvider), action.EquivalenceKey);
        AssertEdit(document, action, expected);
    }

    [Fact]
    public void BulkEditIncludesNestedScopesAndSkipsDuplicateReports()
    {
        const string source = "import A.*\nimport B.*\nnamespace Outer {\n    namespace Inner {\n        import C.*\n        class D {}\n    }\n}";
        const string expected = "import B.*\nnamespace Outer {\n    namespace Inner {\n        class D {}\n    }\n}";
        var document = Create(source);
        var imports = document.SyntaxTree!.GetRoot().DescendantNodes().OfType<ImportDirectiveSyntax>().ToArray();
        Assert.Equal(3, imports.Length);
        var global = Diagnostic.Create(CompilerDiagnostics.ImportDirectiveRedundantWithGlobalImport, imports[0].GetLocation(), "A");
        var fixes = Actions(document, [Unused(imports[2]), global, Unused(imports[0])]);
        var bulk = fixes.Where(f => f.Action.Title == "Remove all redundant or unused imports").ToArray();
        Assert.NotEmpty(bulk);
        foreach (var fix in bulk)
            AssertEdit(document, fix.Action, expected);
    }

    private static Diagnostic Unused(ImportDirectiveSyntax import) =>
        Diagnostic.Create(new UnusedImportDirectiveAnalyzer().SupportedDiagnostics.Single(), import.Name.GetLocation(), import.Name.ToString());

    private static Document Create(string source)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        return document;
    }

    private static IEnumerable<CodeFix> Actions(Document document, Diagnostic[] diagnostics) =>
        document.Solution.Workspace!.GetCodeFixes(document.Project.Id, [new RemoveRedundantImportCodeFixProvider()], diagnostics);

    private static void AssertEdit(Document document, CodeAction action, string expected)
    {
        var changed = action.GetChangedSolution(document.Solution).GetDocument(document.Id)!;
        Assert.Equal(expected, changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
