using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class BodyStyleContractTests
{
    [Theory]
    [InlineData("func Read() -> int { return 42 }", "Read", "RAV9024")]
    [InlineData("func Read() -> int => 42", "Read", "RAV9025")]
    [InlineData("class C { func Read() -> int { 42 } }", "Read", "RAV9024")]
    [InlineData("class C { func Read() -> int => 42 }", "Read", "RAV9025")]
    [InlineData("class C { val X: int { get { return 1 } } }", "get", "RAV9024")]
    [InlineData("class C { val X: int { get => 1 } }", "get", "RAV9025")]
    [InlineData("class C { init() { Setup() } }", "{ Setup() }", "RAV9024")]
    [InlineData("class C { init() => Setup() }", "=> Setup()", "RAV9025")]
    [InlineData("class C { static func ==(a: C, b: C) -> bool { return true } }", "{ return true }", "RAV9024")]
    [InlineData("class C { static func ==(a: C, b: C) -> bool => true }", "=> true", "RAV9025")]
    [InlineData("class C { static func implicit(value: C) -> int { 1 } }", "{ 1 }", "RAV9024")]
    [InlineData("class C { static func implicit(value: C) -> int => 1 }", "=> 1", "RAV9025")]
    public void OnlyTheOppositeStyleIsOffered(string source, string span, string id)
    {
        var diagnostic = Assert.Single(Analyze(source));
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Info, diagnostic.Severity);
        Assert.Equal(source.IndexOf(span, StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(span.Length, diagnostic.Location.SourceSpan.Length);
    }

    [Theory]
    [InlineData("func Run() { }")]
    [InlineData("func Run() { return }")]
    [InlineData("func Run() { let x = 1 }")]
    [InlineData("func Run() { let x = 1\n return x }")]
    [InlineData("interface I { func Run() -> int }")]
    [InlineData("class C { var X: int { get; set; } }")]
    public void NonConvertibleBodiesAreSkipped(string source) => Assert.Empty(Analyze(source));

    private static IEnumerable<Diagnostic> Analyze(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("BodyStyle", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        DiagnosticAnalyzer[] analyzers = [new SingleStatementBlockBodyAnalyzer(), new ExpressionBodyToBlockBodyAnalyzer()];
        foreach (var analyzer in analyzers)
        {
            var result = analyzer.AnalyzeWithResult(compilation, tree, default);
            Assert.True(result.Succeeded);
            foreach (var diagnostic in result.Diagnostics)
                yield return diagnostic;
        }
    }
}
