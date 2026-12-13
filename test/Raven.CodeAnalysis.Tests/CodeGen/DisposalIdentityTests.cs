using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DisposalIdentityTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task UseDisposesWithoutCallingOverloadedInequality(bool suspend)
    {
        var syntax = SyntaxTree.ParseText("""
            import System.*
            import System.Threading.Tasks.*

            public class Resource : IDisposable {
                public static var Comparisons: int = 0
                public static var Disposals: int = 0

                static func ==(left: Resource, right: Resource) -> bool => true

                static func !=(left: Resource, right: Resource) -> bool {
                    Comparisons += 1
                    return false
                }

                func Dispose() -> () {
                    Disposals += 1
                }

                static func Run() -> () {
                    use item = Resource()
                }

                static async func RunAsync(gate: Task) -> Task {
                    use item = Resource()
                    await gate
                }
            }
            """);
        var compilation = Compilation.Create("DisposalIdentity", [syntax], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var resource = loaded.Assembly.GetType("Resource")!;
        if (suspend)
        {
            var gate = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
            var operation = (Task)resource.GetMethod("RunAsync")!.Invoke(null, [gate.Task])!;
            Assert.False(operation.IsCompleted);
            gate.SetResult();
            await operation.WaitAsync(TimeSpan.FromSeconds(10));
        }
        else
        {
            resource.GetMethod("Run")!.Invoke(null, null);
        }

        Assert.Equal(0, resource.GetProperty("Comparisons")!.GetValue(null));
        Assert.Equal(1, resource.GetProperty("Disposals")!.GetValue(null));
    }
}
