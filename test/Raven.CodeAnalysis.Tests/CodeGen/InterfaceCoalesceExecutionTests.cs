using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class InterfaceCoalesceExecutionTests(ITestOutputHelper output)
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void InterfaceJoinPreservesResultTypeAndShortCircuit(bool present)
    {
        var tree = SyntaxTree.ParseText("""
            import System.*
            interface Marker { }
            interface Value { func Read() -> int }
            interface Left : Marker, Value { }
            interface Right : Marker, Value { }
            class First : Left { func Read() -> int => 3 }
            class Second : Right { func Read() -> int => 7 }
            class Probe {
                private static field reads: int = 0
                private static field fallbacks: int = 0
                private static func GetLeft(present: bool) -> Left? {
                    reads++
                    if present { return First() }
                    return null
                }
                private static func GetRight() -> Right {
                    fallbacks++
                    return Second()
                }
                static func Require(value: Left?) -> Value => (Value?)value ?? throw InvalidOperationException("missing")
                static func Run(present: bool) -> int {
                    reads = 0
                    fallbacks = 0
                    let selected: Value = (Value?)GetLeft(present) ?? GetRight()
                    return selected.Read() * 100 + reads * 10 + fallbacks
                }
            }
            """);
        var compilation = Compilation.Create("InterfaceCoalesce" + Guid.NewGuid().ToString("N"), [tree],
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
            Assert.Equal(present ? 310 : 711, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, [present]));
            var require = loaded.Assembly.GetType("Probe")!.GetMethod("Require")!;
            var value = Activator.CreateInstance(loaded.Assembly.GetType("First")!);
            Assert.Same(value, require.Invoke(null, [value]));
            var error = Assert.Throws<System.Reflection.TargetInvocationException>(() => require.Invoke(null, [null]));
            Assert.Equal("missing", Assert.IsType<InvalidOperationException>(error.InnerException).Message);
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Interface coalescing must preserve its declared result type at the control-flow join.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
