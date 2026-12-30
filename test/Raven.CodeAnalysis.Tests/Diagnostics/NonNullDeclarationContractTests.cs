using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class NonNullDeclarationContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("func Read(input: string?) -> unit { }", "string")]
    [InlineData("func Read() -> int? => null", "int")]
    [InlineData("func Read() { var x: int? = null }", "int")]
    [InlineData("class C { val Name: string? = null }", "string")]
    [InlineData("class C { func Read() -> bool? => null }", "bool")]
    [InlineData("class C { val self[index: int]: string? { get => null } }", "string")]
    [InlineData("class C<T> { func Read(input: T?) -> unit { } }", "T")]
    public void SuggestsTheUnderlyingType(string source, string payload)
    {
        var diagnostic = Assert.Single(Analyze(source));
        Assert.Equal("RAV9012", diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Info, diagnostic.Severity);
        Assert.Equal([$"Optional<{payload}>", $"{payload}?"], diagnostic.GetMessageArgs());
        Assert.Equal(source.IndexOf(payload + "?", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(payload.Length + 1, diagnostic.Location.SourceSpan.Length);
    }

    [Theory]
    [InlineData("class C { event Changed: System.Action? }")]
    [InlineData("func F() { let f: System.Action<string?> = (s: string?) => System.Console.WriteLine(s) }")]
    [InlineData("func F() { let value = System.Console.ReadLine() }")]
    [InlineData("func Read(input: int) -> string => input.ToString()")]
    [InlineData("func Read(input: Missing?) -> unit { }")]
    [InlineData("func Read() -> Missing? => null")]
    public void SkipsDeclarationsWithoutAnApplicableSuggestion(string source) =>
        Assert.Empty(Analyze(source));

    private static IEnumerable<Diagnostic> Analyze(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Annotations", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new NonNullDeclarationsAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        return result.Diagnostics;
    }
}
