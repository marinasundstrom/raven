using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableCoalesceTests
{
    [Fact]
    public void NullableFallback_PreservesPresentValuesAndOnlyRunsWhenMissing()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Choose(left: int?, fallback: () -> int?) -> int? => left ?? fallback()
            }
            """);
        var compilation = Compilation.Create("NullableCoalesce", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var choose = loaded.Assembly.GetType("Probe")!.GetMethod("Choose")!
            .CreateDelegate<Func<int?, Func<int?>, int?>>();

        var calls = 0;
        int? Fallback() => ++calls == 1 ? 42 : null;

        Assert.Equal(0, choose(0, Fallback));
        Assert.Equal(7, choose(7, Fallback));
        Assert.Equal(0, calls);
        Assert.Equal(42, choose(null, Fallback));
        Assert.Null(choose(null, Fallback));
        Assert.Equal(2, calls);
    }

    [Theory]
    [InlineData("break", 1)]
    [InlineData("continue", 2)]
    public void LoopTransferFallback_OnlyTransfersWhenMissing(string transfer, int expectedIterations)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Choose(left: int?) -> int {
                    var iterations = 0
                    while iterations < 2 {
                        iterations += 1
                        let value = left ?? {{transfer}}
                        return value + 10
                    }
                    return iterations
                }
            }
            """);
        var compilation = Compilation.Create("LoopTransferFallback", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var choose = loaded.Assembly.GetType("Probe")!.GetMethod("Choose")!
            .CreateDelegate<Func<int?, int>>();

        Assert.Equal(10, choose(0));
        Assert.Equal(17, choose(7));
        Assert.Equal(expectedIterations, choose(null));
    }
}
