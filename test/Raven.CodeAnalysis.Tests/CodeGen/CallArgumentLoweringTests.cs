using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CallArgumentLoweringTests(ITestOutputHelper output)
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task RefArgumentUpdatesOriginalInstanceAcrossAwait(bool heap)
    {
        const string source = """
            import System.Threading.*
            import System.Threading.Tasks.*

            class Probe {
                private field _count: int = 41

                async func Run(gate: Task<int>) -> Task<int> {
                    await gate
                    Interlocked.Increment(ref _count)
                    return _count
                }
            }
            """;
        using var image = Emit(source, heap);
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var type = loaded.Assembly.GetType("Probe")!;
        var gate = new TaskCompletionSource<int>();
        var task = (Task<int>)type.GetMethod("Run")!.Invoke(Activator.CreateInstance(type), [gate.Task])!;
        Assert.False(task.IsCompleted);
        gate.SetResult(0);
        Assert.Equal(42, await task.WaitAsync(TimeSpan.FromSeconds(10)));
    }

    [Fact]
    public void OmittedReferenceArgumentAfterObjectInitializerPreservesType()
    {
        const string source = """
            class Options {
                var Value: int { get; set; }
            }

            class Probe {
                static func Read(options: Options, label: string? = null, offset: int = 0) -> int {
                    return options.Value + offset
                }

                static func Run() -> int => Read(Options() { Value = 40 }, offset: 2)
            }
            """;
        using var image = Emit(source, false);
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        Assert.Equal(42, run.Invoke(null, null));
    }

    private MemoryStream Emit(string source, bool heap)
    {
        var compilation = Compilation.Create("CallArguments" + Guid.NewGuid().ToString("N"),
            [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary).WithHeapAsyncStateMachines(heap));
        var path = Path.Combine(Path.GetTempPath(), compilation.AssemblyName + ".dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Call arguments must match their declared types.");
            return new MemoryStream(File.ReadAllBytes(path));
        }
        finally
        {
            File.Delete(path);
        }
    }
}
