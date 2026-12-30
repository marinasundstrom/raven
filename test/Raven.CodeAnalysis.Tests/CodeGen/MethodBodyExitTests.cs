using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class MethodBodyExitTests
{
    [Theory]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void LambdaAndEnclosingMethodKeepSeparateReturnValuesThroughFinally(OptimizationLevel optimization)
    {
        const string code = """
            public static class Probe {
                public static var Log: int = 0

                public static func Run(value: int) -> int {
                    let pick: System.Func<int, int> = func(input: int) {
                        try {
                            if input < 0 {
                                return 11
                            }
                            return 22
                        } finally {
                            Log = Log * 10 + 1
                        }
                    }

                    try {
                        if value == 0 {
                            return 33
                        }
                        return pick(value) + 1
                    } finally {
                        Log = Log * 10 + 2
                    }
                }
            }
            """;
        var compilation = Compilation.Create("MethodBodyExits", [SyntaxTree.ParseText(code)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
                .WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe", throwOnError: true)!;
        var run = probe.GetMethod("Run")!.CreateDelegate<Func<int, int>>();
        Assert.Equal(12, run(-1));
        Assert.Equal(33, run(0));
        Assert.Equal(23, run(1));
        Assert.Equal(12212, probe.GetProperty("Log")!.GetValue(null));
    }
}
