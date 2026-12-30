using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class AsyncImplicitFieldReadTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public async Task CompoundFieldUpdatesUseOriginalReceiver(bool heap, bool completed)
    {
        var tree = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*
            public class Consumer {
                private var remaining = 43
                public async func Read(gate: Task<int>) -> Task<int> {
                    let consumed = await gate
                    remaining -= consumed
                    return remaining
                }
            }
            """);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithHeapAsyncStateMachines(heap);
        var compilation = Compilation.Create("AsyncImplicitField", [tree], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var type = loaded.Assembly.GetType("Consumer")!;
        var instance = Activator.CreateInstance(type);
        var gate = new TaskCompletionSource<int>();
        if (completed) gate.SetResult(1);
        var task = (Task<int>)type.GetMethod("Read")!.Invoke(instance, [gate.Task])!;
        if (!completed) { Assert.False(task.IsCompleted); gate.SetResult(1); }
        Assert.Equal(42, await task.WaitAsync(TimeSpan.FromSeconds(10)));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public async Task DotNet_UserDisplayClassNamePreservesExplicitReceiver(bool heap)
    {
        var tree = SyntaxTree.ParseText("""
            import System.Threading.Tasks.*

            open class DisplayClassCounter {
                public field Value: int = 1

                async func Read(other: Counter, gate: Task<int>) -> Task<int> {
                    let increment = await gate
                    return Value + other.Value + increment
                }
            }

            class Counter : DisplayClassCounter {}
            """);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithHeapAsyncStateMachines(heap);
        var compilation = Compilation.Create("AsyncFieldOwner", [tree], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var owner = loaded.Assembly.GetType("DisplayClassCounter")!;
        var other = Activator.CreateInstance(loaded.Assembly.GetType("Counter")!);
        owner.GetField("Value")!.SetValue(other, 40);
        var gate = new TaskCompletionSource<int>(TaskCreationOptions.RunContinuationsAsynchronously);
        var task = (Task<int>)owner.GetMethod("Read")!.Invoke(Activator.CreateInstance(owner), [other, gate.Task])!;
        Assert.False(task.IsCompleted);
        gate.SetResult(1);
        Assert.Equal(42, await task.WaitAsync(TimeSpan.FromSeconds(10)));
    }
}
