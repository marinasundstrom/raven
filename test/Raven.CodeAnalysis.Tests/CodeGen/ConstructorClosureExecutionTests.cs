using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ConstructorClosureExecutionTests(ITestOutputHelper output)
{
    [Fact]
    public void ConstructorLocalFunctionCapturesInitializedReceiverAndArgument()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                private readonly field offset: int = 2
                private readonly field answer: int

                init(value: int) {
                    answer = Read()

                    func Read() -> int => offset + value
                }

                static func Run() -> int => Probe(40).answer
            }
            """);
        var compilation = Compilation.Create("ConstructorCapture" + Guid.NewGuid().ToString("N"), [tree],
            TestMetadataReferences.Default, CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N") + ".dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }
            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "The constructor must initialize its receiver before capturing it.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
