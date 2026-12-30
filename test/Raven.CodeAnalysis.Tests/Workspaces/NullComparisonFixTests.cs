using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class NullComparisonFixTests
{
    [Theory]
    [InlineData("x != null", "x is not null")]
    [InlineData("null == x", "x is null")]
    [InlineData("((null)) != (x)", "(x) is not null")]
    [InlineData("x == y", null)]
    [InlineData("x /* reason */ == null", null)]
    [InlineData("null != /* reason */ x", null)]
    [InlineData("F(/* keep */ x) == null", "F(/* keep */ x) is null")]
    public void RewritesOnlyWhenTriviaCanBePreserved(string comparison, string? replacement)
    {
        var source = $"func Test(x: int?) {{ if {comparison} {{ }} }}";
        var document = new Solution(HostServices.Default).AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From(source));
        var tree = document.SyntaxTree!;
        var binary = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>());
        var provider = new PreferIsNullOverEqualityCodeFixProvider();
        var rule = DiagnosticDescriptor.Create(PreferIsNullOverEqualityAnalyzer.DiagnosticId, "Test", null, "", "Replace", "Test", DiagnosticSeverity.Warning);
        var diagnostic = Diagnostic.Create(rule, binary.GetLocation());
        var actions = new List<CodeAction>();
        provider.RegisterCodeFixes(new CodeFixContext(document, diagnostic, default, actions.Add, default));
        if (replacement is null)
        {
            Assert.Empty(actions);
            return;
        }

        var action = Assert.Single(actions);
        Assert.Equal(nameof(PreferIsNullOverEqualityCodeFixProvider), action.EquivalenceKey);
        Assert.Same(WellKnownFixAllProviders.BatchFixer, provider.GetFixAllProvider());
        var changed = action.GetChangedSolution(document.Solution);
        Assert.Equal(source.Replace(comparison, replacement), changed.GetDocument(document.Id)!.Text.ToString());
    }
}
