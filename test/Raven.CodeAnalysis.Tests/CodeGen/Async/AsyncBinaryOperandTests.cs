using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class AsyncBinaryOperandTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task LeftOperandIsEvaluatedOnceBeforeAwait(bool completed)
    {
        var syntax = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*

            public static class Probe {
                static var Reads: int = 0

                private static func Read() -> int {
                    Reads += 1
                    return Reads
                }

                static async func Run(gate: Task<int>) -> Task<int> {
                    return Read() + await gate
                }
            }
            """);
        var compilation = Compilation.Create("AsyncBinary", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var reads = probe.GetProperty("Reads")!;
        var gate = new TaskCompletionSource<int>(TaskCreationOptions.RunContinuationsAsynchronously);
        if (completed)
            gate.SetResult(41);
        var operation = (Task<int>)probe.GetMethod("Run")!.Invoke(null, [gate.Task])!;
        Assert.Equal(completed, operation.IsCompleted);
        Assert.Equal(1, reads.GetValue(null));
        reads.SetValue(null, 10);
        if (!completed)
            gate.SetResult(41);
        Assert.Equal(42, await operation.WaitAsync(TimeSpan.FromSeconds(10)));
        Assert.Equal(10, reads.GetValue(null));
    }

    [Fact]
    public async Task ShortCircuitSkipsPendingRightOperand()
    {
        var syntax = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*

            public static class Probe {
                static async func Run(enabled: bool, gate: Task<bool>) -> Task<bool> {
                    return enabled && await gate
                }
            }
            """);
        var compilation = Compilation.Create("AsyncShortCircuit", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        var gate = new TaskCompletionSource<bool>(TaskCreationOptions.RunContinuationsAsynchronously);
        var skipped = (Task<bool>)run.Invoke(null, [false, gate.Task])!;
        Assert.True(skipped.IsCompletedSuccessfully);
        Assert.False(await skipped);
        var pending = (Task<bool>)run.Invoke(null, [true, gate.Task])!;
        Assert.False(pending.IsCompleted);
        gate.SetResult(true);
        Assert.True(await pending.WaitAsync(TimeSpan.FromSeconds(10)));
    }
}
