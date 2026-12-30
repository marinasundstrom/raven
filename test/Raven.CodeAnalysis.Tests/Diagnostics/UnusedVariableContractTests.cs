using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnusedVariableContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("func Run(input: int) { let spare = 1 }", "spare", "input")]
    [InlineData("class C { func Run(input: int) { let spare = input } }", "spare", null)]
    [InlineData("func Run(input: int) -> int => input", null, null)]
    [InlineData("func Run() { var x = 1\n x = 2 }", "x", null)]
    [InlineData("func Run() { var x = 1\n x += 2 }", null, null)]
    [InlineData("func Run(items: int[], index: int) { items[index] = 2 }", null, null)]
    [InlineData("func Run() { let items: int[] = [1]\n let index = 0\n items[index] = 2 }", null, null)]
    [InlineData("class Box { var X: int = 0 }\nfunc Run(box: Box) { box.X = 1 }", null, null)]
    [InlineData("func Run(input: int) { let x = 1\n let f = func () => x + input\n f() }", null, null)]
    [InlineData("func Run(input: int) { let x = 1\n let f = func () -> int { return x + input }\n f() }", null, null)]
    [InlineData("func Run(input: int) { let f = func (input: int) => input\n f(1) }", null, "input")]
    [InlineData("func Run(input: int) { let f = func (other: int) => input\n f(1) }", null, "other")]
    [InlineData("func Run(input: int) -> string => \"value ${input}\"", null, null)]
    [InlineData("func Run(items: int[]) { for x in items { _ = x } }", null, null)]
    [InlineData("func Run() { let (x, y) = (1, 2)\n _ = x }", "y", null)]
    [InlineData("func Run(_: int) { let _ = 1 }", null, null)]
    [InlineData("func Run() { let spare =\n }", null, null)]
    [InlineData("func Run() { let f = func () -> int { let spare = 1\n return 0 }\n f() }", "spare", null)]
    [InlineData("func Run() { let spare = 1\n let f = func (spare: int) => spare\n f(1) }", "spare", null)]
    [InlineData("func Run() { let spare = 1\n let f = func () -> int { let spare = 2\n return spare }\n f() }", "spare", null)]
    [InlineData("let spare = 42", "spare", null)]
    [InlineData("interface I { func Run(input: int) }\nclass C : I { func Run(input: int) {} }", null, null)]
    [InlineData("open class B { init(value: int) { _ = value } }\nclass D : B { init(input: int) : base(input) {} }", null, null)]
    [InlineData("open class B { init(value: int) { _ = value } }\nclass D : B { init(input: int, spare: int) : base(input) {} }", null, "spare")]
    [InlineData("macro Select(value: int) { let spare = value\n expand value }", "spare", null)]
    [InlineData("macro Select(value: int) { let expansion = value\n match value { _ => expand expansion } }", null, null)]
    [InlineData("func Run(input: int) { let arr: int[] = [1]\n arr[input] += 1 }", null, null)]
    [InlineData("func Run() { var x = 1\n x = x + 1 }", null, null)]
    [InlineData("func Run(input: int) { let value = input\n let next = value\n _ = next }", null, null)]
    public void SeparateAndCombinedAnalyzersAgree(string source, string? local, string? parameter)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Usage", [tree], References, new CompilationOptions(OutputKind.ConsoleApplication));
        var locals = Analyze(new UnusedLocalAnalyzer());
        var parameters = Analyze(new UnusedParameterAnalyzer());
        Check(locals, "RAV9027", local);
        Check(parameters, "RAV9030", parameter);
        var combined = Analyze(new UnusedVariableAnalyzer());
        Assert.Equal(locals.Concat(parameters).Select(Key).OrderBy(k => k.Start),
            combined.Select(Key).OrderBy(k => k.Start));

        Diagnostic[] Analyze(DiagnosticAnalyzer analyzer)
        {
            var result = analyzer.AnalyzeWithResult(compilation, tree, default);
            Assert.True(result.Succeeded);
            Assert.True(analyzer.ConcurrentExecutionEnabled);
            return result.Diagnostics.ToArray();
        }

        static (string Id, int Start) Key(Diagnostic diagnostic) => (diagnostic.Id, diagnostic.Location.SourceSpan.Start);

        void Check(Diagnostic[] diagnostics, string id, string? name)
        {
            if (name is null)
            {
                Assert.Empty(diagnostics);
                return;
            }

            var diagnostic = Assert.Single(diagnostics);
            Assert.Equal(id, diagnostic.Id);
            Assert.Equal(name, Assert.Single(diagnostic.GetMessageArgs()));
            Assert.Equal(source.IndexOf(name, StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
            Assert.Equal(name.Length, diagnostic.Location.SourceSpan.Length);
        }
    }
}
