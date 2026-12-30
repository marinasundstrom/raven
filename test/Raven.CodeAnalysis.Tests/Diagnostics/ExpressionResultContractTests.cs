using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class ExpressionResultContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("func F() -> int { Compute() }", null)]
    [InlineData("func F() -> unit { Compute() }", "Compute()")]
    [InlineData("func F() -> unit { _ = Compute() }", null)]
    [InlineData("func F() -> unit { Compute()\n Log() }", null)]
    [InlineData("func F() -> unit { Compute()\n Log() }", "Compute()", ReturnedValueHandlingMode.Full)]
    [InlineData("func F() -> unit { 2 + Compute()\n Log() }", "2 + Compute()")]
    [InlineData("func F() -> unit { (42)\n Log() }", "(42)")]
    [InlineData("func F() -> int { let x = { 42 }\n x }", null)]
    [InlineData("func F(x: bool) -> int => if x { 1 } else { 2 }", null)]
    [InlineData("func F(x: bool) -> int { let y = if x { 1 } else { 2 }\n y }", null)]
    [InlineData("func F(x: int) -> int { let y = match x { 0 => { 1 }, _ => { 2 } }\n y }", null)]
    [InlineData("class C { val Value: int { get { 42 } } }", null)]
    [InlineData("class C { func F() -> int { 42 } }", null)]
    [InlineData("class C { func F() -> unit { 42 } }", "42")]
    [InlineData("let action: System.Action = () => { Compute() }", "Compute()")]
    [InlineData("let get: System.Func<int> = () => { Compute() }", null)]
    public void ExpressionResult(string declaration, string? expected, ReturnedValueHandlingMode mode = ReturnedValueHandlingMode.Off) =>
        Check(new UnusedExpressionResultAnalyzer(), "RAV9034",
            "func Compute() -> int { 40 }\nfunc Log() -> unit { }\n" + declaration, expected, mode);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("Task", "Task.CompletedTask")]
    [InlineData("Task<int>", "Task.FromResult(42)")]
    [InlineData("ValueTask", "ValueTask.CompletedTask")]
    [InlineData("ValueTask<int>", "ValueTask<int>(42)")]
    public void DotNet_IgnoredTasksInSyncAndAsyncBodies(string type, string value)
    {
        var prefix = $"import System.Threading.Tasks.*\nfunc Test() -> {type} {{ return {value} }}\n";
        Check(new UnawaitedTaskAnalyzer(), "RAV9038", prefix + "func F() -> unit { Test() }", "Test()");
        Check(new UnawaitedTaskAnalyzer(), "RAV9038", prefix + "async func F() -> Task { Test() }", "Test()");
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("func F() -> Task { Test() }", null)]
    [InlineData("func F() -> Task { return Test() }", null)]
    [InlineData("async func F() -> Task { await Test() }", null)]
    [InlineData("func F() -> unit { _ = Test() }", null)]
    [InlineData("func F() -> unit { (Test()) }", "(Test())")]
    [InlineData("func F() -> unit { if true { Test() } }", "Test()")]
    [InlineData("func F() -> unit { let run = async func () -> Task { Test() } }", "Test()")]
    [InlineData("class C { func Run() -> Task { Test() } }\nfunc F(c: C?) -> unit { c?.Run() }", "c?.Run()")]
    public void DotNet_TaskConsumption(string declaration, string? expected) =>
        Check(new UnawaitedTaskAnalyzer(), "RAV9038",
            "import System.Threading.Tasks.*\nfunc Test() -> Task { return Task.CompletedTask }\n" + declaration, expected);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("func F(xs: ImmutableList<int>) -> unit { xs.Add(4) }", "xs.Add(4)")]
    [InlineData("func F(xs: ImmutableArray<int>) -> unit { xs.Add(4) }", "xs.Add(4)")]
    [InlineData("func F(xs: ImmutableList<int>) -> unit { let ys = xs.Add(4) }", null)]
    [InlineData("func F(xs: ImmutableList<int>) -> unit { xs.Contains(4) }", null)]
    [InlineData("func F(xs: ImmutableList<int>) -> ImmutableList<int> { xs.Add(4) }", null)]
    [InlineData("func F() -> unit { let xs = [1, 2, 3]\n xs.Add(4) }", null)]
    [InlineData("func F(x: bool, xs: ImmutableArray<int>) -> ImmutableArray<int> => if x { [] } else { xs.Add(4) }", null)]
    public void DotNet_ImmutableOperation(string declaration, string? expected) =>
        Check(new ImmutableCollectionOperationResultAnalyzer(), "RAV9026",
            "import System.Collections.Immutable.*\n" + declaration, expected);

    [Fact]
    [Trait("Target", "Shared")]
    public void HandlingObligationsSurviveNestedUnwrap()
    {
        const string source = """
            namespace System
            public union Optional<T> {
                case Some(T)
                case None
            }
            public union Result<T, E> {
                case Ok(T)
                case Failure(E)
            }
            class Reader {
                func Read(value: Optional<int>) -> Optional<int> => value
                func Nested(value: Result<Optional<int>, string>) -> Result<Optional<int>, string> => value
                func Run(result: Result<Optional<int>, string>, option: Optional<int>) -> unit {
                    Nested(result)
                    Read(option)
                    Nested(result)!
                    _ = Nested(result)
                    _ = option
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Results", [tree],
            References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new UnusedExpressionResultAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        Assert.All(result.Diagnostics, d => Assert.Equal("RAV9034", d.Id));
        Assert.Equal(["Nested(result)", "Read(option)", "Nested(result)!"], result.Diagnostics.Select(d =>
            source.Substring(d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
    }

    private static void Check(DiagnosticAnalyzer analyzer, string id, string source, string? expected,
        ReturnedValueHandlingMode mode = ReturnedValueHandlingMode.Off)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Results", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithReturnedValueHandlingMode(mode));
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
        Assert.Same(tree, diagnostic.Location.SourceTree);
        var span = diagnostic.Location.SourceSpan;
        Assert.Equal(source.LastIndexOf(expected, StringComparison.Ordinal), span.Start);
        Assert.Equal(expected, source.Substring(span.Start, span.Length));
    }
}
