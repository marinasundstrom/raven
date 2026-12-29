using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnsafeUnwrapContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("Optional<int>", "value!", "!", "Optional", "None", "Some and None")]
    [InlineData("Result<string, int>", "value!.Length", "!", "Result", "Failure", "Ok and Failure")]
    [InlineData("Optional<int>", "value.Expect()", "Expect", "Optional", "None", "Some and None")]
    [InlineData("Result<int, string>", "value.Unwrap()", "Unwrap", "Result", "Failure", "Ok and Failure")]
    [InlineData("Result<int, string>", "value.UnwrapOrThrow()", "UnwrapOrThrow", "Result", "Failure", "Ok and Failure")]
    [InlineData("Result<int, string>", "value.UnwrapError()", "UnwrapError", "Result", "Ok", "Ok and Failure")]
    [InlineData("Result<int, string>", "value!", "!", "Result", "Error", "Ok and Error")]
    [InlineData("Result<int, string>", "value.UnwrapError()", "UnwrapError", "Result", "Ok", "Ok and Error")]
    public void ReportsExactExtraction(string type, string expression, string token, string receiver, string state, string cases)
    {
        var source = Source(type, expression, cases == "Ok and Error" ? "Error" : "Failure");
        var diagnostic = Assert.Single(Analyze(source));
        Assert.Equal("RAV9037", diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Warning, diagnostic.Severity);
        Assert.Equal([token, receiver, state, cases], diagnostic.GetMessageArgs().Select(arg => arg?.ToString()));
        Assert.Equal(source.LastIndexOf(token, StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(token.Length, diagnostic.Location.SourceSpan.Length);
    }

    [Theory]
    [InlineData("int?", "value!")]
    [InlineData("string?", "value!")]
    [InlineData("Optional<int>?", "value!")]
    [InlineData("bool", "!value")]
    [InlineData("Result<int, string>", "value.UnwrapOr(42)")]
    public void IgnoresSuppressionNegationAndFallback(string type, string expression) =>
        Assert.Empty(Analyze(Source(type, expression, "Failure")));

    [Theory]
    [InlineData("System", "class Box { class Optional<T> { func Unwrap() -> int => 1 } }", "Box.Optional<int>")]
    [InlineData("System", "class Box { class Result<T, E> { func Unwrap() -> int => 1 } }", "Box.Result<int, string>")]
    [InlineData("Other", "class Optional<T> { func Unwrap() -> int => 1 }", "Optional<int>")]
    [InlineData("System", "class Result<T> { func Unwrap() -> int => 1 }", "Result<int>")]
    public void IgnoresUnrelatedReceivers(string ns, string declaration, string type) =>
        Assert.Empty(Analyze($"namespace {ns}\n{declaration}\nclass Reader {{ func Read(value: {type}) -> int => value.Unwrap() }}", verifyInvocation: true));

    [Fact]
    public void ReportsInstanceExtraction()
    {
        const string source = """
            namespace System
            class Optional<T> {
                func Unwrap() -> T => default
            }
            class Reader {
                func Read(value: Optional<int>) -> int => value.Unwrap()
            }
            """;
        var diagnostic = Assert.Single(Analyze(source));
        Assert.Equal("RAV9037", diagnostic.Id);
        Assert.Equal(source.LastIndexOf("Unwrap", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
    }

    private static string Source(string type, string expression, string failure) => $$"""
        namespace System
        public union Optional<T> {
            case Some(T)
            case None
        }
        public union Result<T, E> {
            case Ok(T)
            case {{failure}}(E)
        }
        extension OptionalExtensions<T> for Optional<T> {
            func Expect() -> T => default
        }
        extension ResultExtensions<T, E> for Result<T, E> {
            func Unwrap() -> T => default
            func UnwrapOrThrow() -> T => default
            func UnwrapError() -> E => default
            func UnwrapOr(other: T) -> T => other
        }
        class Reader {
            func Read(value: {{type}}) -> unit {
                let extracted = {{expression}}
            }
        }
        """;

    private static IEnumerable<Diagnostic> Analyze(string source, bool verifyInvocation = false)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Unwrap", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (verifyInvocation)
        {
            var call = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
            Assert.NotNull(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        }

        var result = new UnsafeUnwrapAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        return result.Diagnostics;
    }
}
