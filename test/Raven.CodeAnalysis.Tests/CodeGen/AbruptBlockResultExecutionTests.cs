using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class AbruptBlockResultExecutionTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void TerminalMatchArmPreservesLaterCallAndResourceCleanup(bool throwFirst, bool useResource)
    {
        var firstArm = throwFirst ? "throw InvalidOperationException(\"expected\")" : "return 1";
        var source = $$"""
            import System.*
            class Tracker : IDisposable {
                static var Disposals: int
                func Dispose() -> unit { Disposals += 1 }
            }
            class Probe {
                static func Run(flag: bool) -> int {
                    {{(useResource ? "use resource = Tracker()" : "")}}
                    let captured = 1
                    func Local(first: int, second: int, params values: int[]) -> int {
                        return captured + first + second + values.Length
                    }
                    flag match {
                        true => { {{firstArm}} }
                        false => { return Local(1, 2, 3, 4) }
                    }
                }
            }
            """;
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
            .Select(path => MetadataReference.CreateFromFile(path)).ToArray();
        var compilation = Compilation.Create("AbruptBlock" + Guid.NewGuid().ToString("N"),
            [SyntaxTree.ParseText(source)], references, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        Assert.Equal(6, method.Invoke(null, [false]));
        if (throwFirst)
        {
            var thrown = Assert.Throws<TargetInvocationException>(() => method.Invoke(null, [true]));
            Assert.Equal("expected", Assert.IsType<InvalidOperationException>(thrown.InnerException).Message);
        }
        else
        {
            Assert.Equal(1, method.Invoke(null, [true]));
        }
        Assert.Equal(useResource ? 2 : 0, loaded.Assembly.GetType("Tracker")!.GetProperty("Disposals")!.GetValue(null));
    }
}
