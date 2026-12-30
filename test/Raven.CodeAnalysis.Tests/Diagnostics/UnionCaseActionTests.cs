using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnionCaseActionTests
{
    [Theory]
    [InlineData(true, "let x = Shape.Circle(1)", "let x: Shape = .Circle(1)")]
    [InlineData(false, "Shape.Circle(1)", ".Circle(1)")]
    public void RewritesOnlyTheOriginalSource(bool declaration, string original, string replacement)
    {
        var provider = Provider(declaration);
        var source = "func F() { " + (declaration ? "" : "let x: Shape = ") + original + " }";
        var document = CreateDocument(source);
        var action = Assert.Single(GetActions(provider, document, original, replacement));
        Assert.Equal(provider.GetType().Name, action.EquivalenceKey);
        Assert.Equal(source.Replace(original, replacement), action.GetChangedSolution(document.Solution).GetDocument(document.Id)!.Text.ToString());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RejectsMissingOrStaleRewritesEvenWhenDiagnosticContainsATypeName(bool declaration)
    {
        var provider = Provider(declaration);
        var document = CreateDocument("func F() { let x = Shape.Circle(2) }");
        Assert.Empty(GetActions(provider, document, null, null));
        Assert.Empty(GetActions(provider, document, declaration ? "let x = Shape.Circle(1)" : "Shape.Circle(1)", ".Circle(1)"));
    }

    [Fact]
    public void RefactoringUsesTheSelectedUnionCase()
    {
        const string source = """
            func Run() {
                let x: Shape = Shape.Circle(1)
                let y: Shape = Shape.Circle(2)
            }
            union Shape { case Circle(radius: int) }
            """;
        var document = CreateDocument(source);
        var selection = new TextSpan(source.IndexOf("Circle(2)", StringComparison.Ordinal), 0);
        var actions = new List<CodeAction>();
        new TargetTypedUnionCaseRefactoringProvider().RegisterRefactorings(
            new CodeRefactoringContext(document, selection, actions.Add, default));
        var action = Assert.Single(actions);
        Assert.Equal(source.Replace("Shape.Circle(2)", ".Circle(2)"),
            action.GetChangedSolution(document.Solution).GetDocument(document.Id)!.Text.ToString());
    }

    private static Document CreateDocument(string source)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("Shapes").Projects.Single()
            .AddDocument("Shape.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        return document;
    }

    private static CodeFixProvider Provider(bool declaration) => declaration
        ? new PreferTargetTypedUnionCaseCodeFixProvider()
        : new PreferTargetTypedUnionCaseInTargetTypedContextCodeFixProvider();

    private static List<CodeAction> GetActions(CodeFixProvider provider, Document document, string? original, string? replacement)
    {
        var rule = DiagnosticDescriptor.Create(Assert.Single(provider.FixableDiagnosticIds), "Test", null, "", "{0} {1}", "Test", DiagnosticSeverity.Warning);
        var span = new TextSpan(document.Text.ToString().IndexOf("Shape.Circle", StringComparison.Ordinal),
            provider is PreferTargetTypedUnionCaseCodeFixProvider ? "Shape".Length : "Shape.Circle(1)".Length);
        var diagnostic = new Diagnostic(rule, Location.Create(document.SyntaxTree!, span), ["Circle", "Shape"],
            properties: original is null ? null : SuggestionsDiagnosticProperties.CreateRewriteSuggestion(original, replacement!));
        var actions = new List<CodeAction>();
        provider.RegisterCodeFixes(new CodeFixContext(document, diagnostic, default, actions.Add, default));
        return actions;
    }
}
