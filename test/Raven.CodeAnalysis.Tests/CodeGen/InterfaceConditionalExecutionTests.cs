using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class InterfaceConditionalExecutionTests(ITestOutputHelper output)
{
    [Fact]
    public void DotNetConditionalPreservesInterfaceAcrossDifferentImplementations()
    {
        var tree = SyntaxTree.ParseText("""
            interface Value { func Read() -> int }
            class First : Value { func Read() -> int => 3 }
            class Second : Value { func Read() -> int => 7 }
            class Probe {
                static func Run(flag: bool) -> int {
                    let selected: Value = if flag { First() } else { Second() }
                    return selected.Read()
                }
            }
            """);
        var compilation = Compilation.Create("InterfaceConditional" + Guid.NewGuid().ToString("N"), [tree],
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
            var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
            Assert.Equal(3, run.Invoke(null, [true]));
            Assert.Equal(7, run.Invoke(null, [false]));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Both branches must produce the declared interface.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
