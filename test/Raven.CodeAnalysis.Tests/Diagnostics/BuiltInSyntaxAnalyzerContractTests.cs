using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class BuiltInSyntaxAnalyzerContractTests
{
    [Theory]
    [InlineData("func Test() { throw Exception(\"boom\") }", "throw Exception(\"boom\")")]
    [InlineData("func Test(name: string?) -> string {\n let value = name ?? {\n throw Exception(\"missing\")\n }\n value\n}", "throw Exception(\"missing\")")]
    [InlineData("func Test() -> int { return 42 }", null)]
    public void ExpectedFailure(string source, string? expected) =>
        Check(new ThrowStatementUseResultAnalyzer(), source, "RAV9013", expected);

    [Theory]
    [InlineData("x != null", true)]
    [InlineData("((null)) == x", true)]
    [InlineData("x == (null)", true)]
    [InlineData("x == 1", false)]
    [InlineData("x is null", false)]
    [InlineData("missing == null", false)]
    public void NullComparison(string comparison, bool reports) =>
        Check(new PreferIsNullOverEqualityAnalyzer(), "func Run(x: int?) { if " + comparison + " { } }",
            "RAV9015", reports ? comparison : null);

    private static void Check(DiagnosticAnalyzer analyzer, string source, string id, string? expected)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("SyntaxAnalyzer", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        if (expected is null)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Warning, diagnostic.Severity);
        Assert.True(diagnostic.Descriptor.IsEnabledByDefault);
        Assert.Same(tree, diagnostic.Location.SourceTree);
        var span = diagnostic.Location.SourceSpan;
        Assert.Equal(source.IndexOf(expected, StringComparison.Ordinal), span.Start);
        Assert.Equal(expected, source.Substring(span.Start, span.Length));
    }
}
