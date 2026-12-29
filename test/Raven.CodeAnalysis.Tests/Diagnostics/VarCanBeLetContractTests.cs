using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class VarCanBeLetContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("let x = 1", null)]
    [InlineData("var x = 1", "x")]
    [InlineData("var x = 1\nx = 2", null)]
    [InlineData("func F() { var x = 1 }", "x")]
    [InlineData("class C { init() { var x = 1 } }", "x")]
    [InlineData("class C { func F() { var x = 1 } }", "x")]
    [InlineData("class C { func F() { var x = 1\nx += 2 } }", null)]
    [InlineData("class C { func F() { var x = 1\nx++ } }", null)]
    [InlineData("class C { func F() { var x = 1\n--x } }", null)]
    [InlineData("class C { func F() { var x = 1\nif true { x = 3 } } }", null)]
    [InlineData("class C { func F() { var x = 1\nwhile x < 3 { x += 1 } } }", null)]
    [InlineData("class C { func F() { var x = 1\nlet y = x = 3 } }", null)]
    [InlineData("class C { func F() { var x = 1\nint.TryParse(\"2\", out x) } }", null)]
    [InlineData("class C { func F() { var x = 1, y = 2\nx = 3 } }", null)]
    [InlineData("class C { func F() { var x = 1, y = 2\ny = 3 } }", null)]
    [InlineData("class C { func F() { var x = 1, y = 2\n(x, y) = (y, x) } }", null)]
    [InlineData("class C { func F() { var x = 1, y = 2\n[x, y] = [3, 4] } }", null)]
    [InlineData("class C { func F() { var x = 1\nlet read = func () => x } }", null)]
    [InlineData("class C { func F() { var x = 1\nlet read = func (x: int) => x } }", "x")]
    [InlineData("class C { func F() { var x = 1\nfunc Read() -> int => x } }", null)]
    [InlineData("class C { func F() { func Read() -> int { var x = 1\nreturn x } } }", "x")]
    [InlineData("class C { func F() { let read = func () -> int { var x = 1\nreturn x } } }", "x")]
    [InlineData("class C { func F() { let read = func () { var x = 1\nlet inner = func () => x } } }", null)]
    [InlineData("class C { func Change(ref value: int) {}\nfunc F() { var x = 1\nChange(ref x) } }", null)]
    [InlineData("class C { func F() { var x = 1, y = 2\nlet read = func () => y } }", null)]
    [InlineData("class C { func F() { var x = 1\nlet read = func () => 1 } }", "x")]
    [InlineData("class C { func F() { var x = 1\nlet read = func () { var y = 2\ny = x } } }", null)]
    [InlineData("class C { func F() { var x = 1\nlet read = func () { var y = 2\ny = 3 } } }", "x")]
    [InlineData("class C { func F() { var x = 1\nlet a = [0, 1]\na[x++] = 3 } }", null)]
    public void SuggestsOnlySafeBindings(string source, string? expected)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        var compilation = Compilation.Create("Bindings", [tree], References,
            new CompilationOptions(OutputKind.ConsoleApplication).WithFrameworkProjectionMode(FrameworkProjectionMode.None));
        var result = new VarCanBeLetAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        if (expected is null)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("RAV9004", diagnostic.Id);
        Assert.Equal(expected, Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Equal(source.IndexOf("var", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(3, diagnostic.Location.SourceSpan.Length);
    }
}
