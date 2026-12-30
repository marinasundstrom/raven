using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CallableCompatibilityExecutionTests
{
    [Theory]
    [InlineData("Task", false)]
    [InlineData("ValueTask", false)]
    [InlineData("Task", true)]
    [InlineData("ValueTask", true)]
    public async Task AsyncCallbackUsesTheSelectedTaskShape(string shape, bool generic)
    {
        var returnType = generic ? shape + "<int>" : shape;
        var body = generic ? "{ await Task.Yield(); return 42 }" : "{ await Task.Yield() }";
        var invocation = generic ? "return await Use(async () => " + body + ")" : "await Use(async () => " + body + "); return 42";
        var source = $$"""
            import System.*
            import System.Threading.Tasks.*
            public class Probe {
                static func Use(callback: Func<{{returnType}}>) -> {{returnType}} => callback()
                static async func Run() -> Task<int> {
                    {{invocation}}
                }
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("CallableAsyncShape", [SyntaxTree.ParseText(source)], references,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        var task = Assert.IsAssignableFrom<Task<int>>(run.Invoke(null, null));
        Assert.Equal(42, await task.WaitAsync(TimeSpan.FromSeconds(10)));
    }

    [Theory]
    [InlineData("ref")]
    [InlineData("in")]
    [InlineData("out")]
    public void ByRefMethodReferenceRejectsDifferentStorageTypes(string kind)
    {
        var body = kind == "out" ? "{ value = \"assigned\" }" : "{}";
        var source = $$"""
            delegate Callback({{kind}} value: string) -> ()
            class C {
                static func Write({{kind}} value: object) {{body}}
                static func Build() {
                    let callback: Callback = Write
                }
            }
            """;
        var compilation = Compilation.Create("ByRefCallback", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV2203");
    }
}
