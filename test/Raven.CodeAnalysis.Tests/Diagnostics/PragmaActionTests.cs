using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class PragmaActionTests
{
    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    [InlineData("\r")]
    public void IndentedLineKeepsItsLineEnding(string newline)
    {
        var prefix = "func F() {" + newline;
        var body = "\tlet x = 1" + newline + "}";
        Assert.Equal(prefix + "\t#pragma warning disable-next-line USR1" + newline + body, Apply(prefix + body));
    }

    [Theory]
    [InlineData("#pragma warning disable-next-line ")]
    [InlineData("// raven pragma warning disable-next-line ")]
    public void SecondSuppressionKeepsBothIdsOnTheSameLine(string directive)
    {
        var source = directive + "USR2, USR3\nlet x = 1";
        var result = Apply(source)!;
        Assert.Equal(directive + "USR1 USR2, USR3\nlet x = 1", result);
        var tree = SyntaxTree.ParseText(result);
        var map = SourceDiagnosticSuppressionMap.Create(tree);
        var location = Location.Create(tree, new TextSpan(result.IndexOf("x =", StringComparison.Ordinal), 1));
        foreach (var id in new[] { "USR1", "USR2", "USR3", "USR4" })
        {
            var rule = DiagnosticDescriptor.Create(id, "Test", null, "", "Test", "Test", DiagnosticSeverity.Warning);
            Assert.Equal(id != "USR4", map.IsSuppressed(Diagnostic.Create(rule, location)));
        }
    }

    [Theory]
    [InlineData("usr1, USR2")]
    [InlineData("USR1;")]
    [InlineData("*")]
    [InlineData("")]
    public void AlreadySuppressed(string ids) =>
        Assert.Null(Apply("#pragma warning disable-next-line " + ids + "\nlet x = 1"));

    [Fact]
    public void SkipsErrorsAndUnreachableCode()
    {
        Assert.Null(Apply("let x = 1", severity: DiagnosticSeverity.Error));
        Assert.Null(Apply("let x = 1", CompilerDiagnostics.UnreachableCodeDetected.Id));
    }

    private static string? Apply(string source, string id = "USR1", DiagnosticSeverity severity = DiagnosticSeverity.Warning)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(source));
        var rule = DiagnosticDescriptor.Create(id, "Test", null, "", "Test", "Test", severity);
        var span = new TextSpan(source.IndexOf("x =", StringComparison.Ordinal), 1);
        var diagnostic = Diagnostic.Create(rule, Location.Create(document.SyntaxTree!, span));
        var actions = new List<CodeAction>();
        var provider = new PragmaWarningSuppressionCodeFixProvider();
        provider.RegisterCodeFixes(new CodeFixContext(document, diagnostic, default, actions.Add, default));
        if (actions.Count == 0)
            return null;
        var action = Assert.Single(actions);
        Assert.Equal($"{nameof(PragmaWarningSuppressionCodeFixProvider)}:{id}", action.EquivalenceKey);
        return action.GetChangedSolution(document.Solution).GetDocument(document.Id)!.Text.ToString();
    }
}
