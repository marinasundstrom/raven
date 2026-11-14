using System.Reflection;
using System.Runtime.Loader;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class OptionalBeforeParamsTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("params values: int[]")]
    [InlineData("values: int[] ...")]
    public void OptionalThenParamsSupportsOmittedExpandedAndNamedCalls(string parameters)
    {
        var source = $$"""
            public class Calls {
                public static func Count(prefix: int = 7, {{parameters}}) -> int => prefix + values.Length
                public static func Run() -> int => Count() + Count(2, 3, 4) + Count(values: [1])
            }
            """;
        var (compilation, _) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        stream.Position = 0;
        var context = new AssemblyLoadContext(nameof(OptionalBeforeParamsTests), isCollectible: true);
        try
        {
            var type = context.LoadFromStream(stream).GetType("Calls")!;
            Assert.Equal(19, type.GetMethod("Run")!.Invoke(null, null));
            var parametersInfo = type.GetMethod("Count")!.GetParameters();
            Assert.Equal(7, parametersInfo[0].DefaultValue);
            Assert.NotNull(parametersInfo[1].GetCustomAttribute<ParamArrayAttribute>());
        }
        finally
        {
            context.Unload();
        }
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void RequiredParameterAfterOptionalRemainsInvalid()
    {
        var (compilation, _) = CreateCompilation("class C { static func F(first: int = 1, second: int) -> int => second }");
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.OptionalParameterMustBeTrailing.Id);
    }
}
