using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class ConversionCastActionTests
{
    [Theory]
    [InlineData("int", "x", "(int)x")]
    [InlineData("int", "x + y", "(int)(x + y)")]
    [InlineData("int", "x /* left */ + y", "(int)(x /* left */ + y)")]
    [InlineData("int", "x * y + 1", "(int)(x * y + 1)")]
    [InlineData("double", "(double)1", "1")]
    [InlineData("double", "(double) /* keep */ 1", "/* keep */ 1")]
    public void AppliesConversionToTheWholeExpression(string target, string expression, string expected)
    {
        var prefix = $"func Test(x: double, y: double) {{\n    let value: {target} = ";
        const string suffix = "\n}";
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(prefix + expression + suffix));
        workspace.OpenSolution(document.Solution);
        var tree = document.SyntaxTree!;
        var compilation = Compilation.Create("Conversions", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics(),
            d => d.Id == CompilerDiagnostics.ExplicitConversionExists.Id || d.Id == CompilerDiagnostics.RedundantExplicitCast.Id);
        var provider = new ConversionCastCodeFixProvider();
        var action = Assert.Single(workspace.GetCodeFixes(document.Project.Id, [provider], [diagnostic])).Action;
        var changed = action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
        Assert.Equal(prefix + expected + suffix, changed.Text.ToString());
        var updated = Compilation.Create("Updated", [changed.SyntaxTree!], compilation.References.ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(updated.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error || d.Id == diagnostic.Id);
    }
}
