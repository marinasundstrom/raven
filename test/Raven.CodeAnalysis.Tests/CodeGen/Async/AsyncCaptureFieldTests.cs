using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen.Async;

[Trait("Target", "DotNet")]
public sealed class AsyncCaptureFieldTests
{
    [Fact]
    public async Task DotNetAsyncCapturesDoNotAliasMachineFields()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*

            public class Probe {
                static async func Value(state: int, builder: int) -> Task<int> {
                    await Task.Yield()
                    return state + builder
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("AsyncCaptures", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, useRuntimeAsync: false));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Value")!;
        var result = (Task<int>)method.Invoke(null, [17, 25])!;
        Assert.Equal(42, await result.WaitAsync(TimeSpan.FromSeconds(10)));
    }
}
