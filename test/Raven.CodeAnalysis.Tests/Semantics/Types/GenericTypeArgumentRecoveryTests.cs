using System.Linq;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class GenericTypeArgumentRecoveryTests : CompilationTestBase
{
    [Fact]
    public void MalformedGenericTypeArgumentList_DoesNotThrowDuringBinding()
    {
        var source = """
            let test: Result<int, [string> = .Ok(42)
            """;

        var (compilation, _) = CreateCompilation(source);

        var exception = Record.Exception(() => compilation.GetDiagnostics().ToArray());

        Assert.Null(exception);
    }
    [Theory]
    [InlineData("import System.Linq.*\nlet values = [1, 2]\nlet map = values.ToDictionary(func(x) => x, func(x) { return x })")]
    [InlineData("func Apply<T>(value: T, f: (T) -> T) -> T => f(value)\nlet value = Apply(1, func(x) { return x })")]
    [InlineData("func Identity<T>(value: T) -> T => value\nlet value = Identity<int>(,)")]
    public void MalformedGenericInvocationReportsDiagnosticsInsteadOfThrowing(string source)
    {
        var (compilation, _) = CreateCompilation(source);

        var diagnostics = compilation.GetDiagnostics().ToArray();
        Assert.Contains(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        using var output = new System.IO.MemoryStream();
        var result = compilation.Emit(output);
        Assert.False(result.Success);
        Assert.Contains(result.Diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }
}
