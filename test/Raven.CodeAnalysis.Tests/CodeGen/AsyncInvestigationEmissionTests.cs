using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Collection("Debug utility process state")]
[Trait("Target", "DotNet")]
public sealed class AsyncInvestigationEmissionTests
{
    [Theory]
    [InlineData(false, false, false, "Step")]
    [InlineData(false, true, true, "Step")]
    [InlineData(true, false, true, "Step")]
    [InlineData(true, true, false, "Step")]
    [InlineData(false, false, true, "Step{test}")]
    [InlineData(false, false, false, null)]
    public async Task DotNet_AsyncInvestigationPreservesStaticMethodResult(bool generic, bool heap, bool qualify, string? step)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Threading.Tasks.*

            class Probe {
                static async func Read_Value{{(generic ? "<T>" : "")}}() -> Task<int> {
                    await Task.Yield()
                    return 42
                }
            }
            """);
        var scope = qualify ? AsyncInvestigationPointerLabelScope.IncludeAsyncMethodName : AsyncInvestigationPointerLabelScope.FieldOnly;
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, useRuntimeAsync: false)
            .WithHeapAsyncStateMachines(heap)
            .WithAsyncInvestigation(step is null ? null : AsyncInvestigationOptions.Enable(step, scope));
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("AsyncInvestigation", [tree], references, options);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Read_Value")!;
        if (generic)
            method = method.MakeGenericMethod(typeof(int));

        using var trace = new StringWriter();
        var original = Console.Out;
        try
        {
            Console.SetOut(trace);
            var task = (Task<int>)method.Invoke(null, null)!;
            Assert.Equal(42, await task.WaitAsync(TimeSpan.FromSeconds(10)));
        }
        finally
        {
            Console.SetOut(original);
        }

        var text = trace.ToString();
        if (step is null)
        {
            Assert.Empty(text);
            return;
        }

        var prefix = qualify ? $"{step}/Read_Value:" : $"{step}:";
        Assert.Contains(prefix + "_state:store -> 0x", text);
        Assert.Contains(prefix + "_state:load -> 0x", text);
        Assert.Contains(prefix + "_builder:addr -> 0x", text);
        Assert.Contains(prefix + "<>awaiter0:store -> 0x", text);
    }
}
