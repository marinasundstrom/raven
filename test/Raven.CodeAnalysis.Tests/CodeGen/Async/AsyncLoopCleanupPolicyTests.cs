using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class AsyncLoopCleanupPolicyTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task EnumeratorSurvivesSuspensionAndDisposesWithTheSelectedPolicy(bool unwind)
    {
        var syntax = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*

            public interface ResourceProtocol {
                func Dispose() -> unit
            }

            public class Items {
                func GetEnumerator() -> Cursor => Cursor()
            }

            public class Cursor : ResourceProtocol {
                private var index: int = 0

                func MoveNext() -> bool {
                    index += 1
                    return index <= 2
                }

                val Current: int => index

                func Dispose() {
                    Probe.Disposals += 1
                }
            }

            public static class Probe {
                static var Disposals: int = 0

                static async func Run(gate: Task<int>) -> Task<int> {
                    for item in Items() {
                        let value = await gate
                        return item + value
                    }
                    return 0
                }
            }
            """);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithAsyncExceptionCapture(false)
            .WithRuntimeDisposalContract(new("AsyncLoopCleanup", "ResourceProtocol",
                UseExceptionHandling: unwind, AllowAsyncScopeExitCleanup: true));
        var compilation = Compilation.Create("AsyncLoopCleanup", [syntax], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var disposals = probe.GetProperty("Disposals")!;
        var gate = new TaskCompletionSource<int>(TaskCreationOptions.RunContinuationsAsynchronously);
        var operation = (Task<int>)probe.GetMethod("Run")!.Invoke(null, [gate.Task])!;
        Assert.False(operation.IsCompleted);
        Assert.Equal(0, disposals.GetValue(null));
        gate.SetResult(41);
        Assert.Equal(42, await operation.WaitAsync(TimeSpan.FromSeconds(10)));
        Assert.Equal(1, disposals.GetValue(null));

        var moveNext = Assert.Single(probe.GetNestedTypes(BindingFlags.NonPublic | BindingFlags.Public)
            .Select(t => t.GetMethod("MoveNext", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic))
            .OfType<MethodInfo>());
        if (!unwind)
            Assert.Empty(moveNext.GetMethodBody()!.ExceptionHandlingClauses);
    }
}
