using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class PropagationReturnTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNet_UserMoveNextPreservesResult(bool fail, bool useResources)
        => Check(fail, useResources, true);

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_PropagationBeforeExplicitCleanup(bool fail)
        => Check(fail, true, false);

    private static void Check(bool fail, bool useResources, bool protectedExit)
    {
        var resources = useResources ? """
            use outer = Resource(3)
            use inner = Resource(2)
            """ : "";
        var expected = useResources ? 123 : 1;
        var code = $$"""
            import System.*

            class Resource(val id: int) : IDisposable {
                func Dispose() -> unit {
                    Probe.Record(id)
                }
            }

            class Builder {
                func SetResult(value: int) -> unit {}
            }

            class Probe {
                private field _state: int = 0
                private field _builder: Builder = Builder()
                private static var trace: int = 0

                static func Record(id: int) -> unit {
                    trace = trace * 10 + id
                }

                private func Read(fail: bool) -> Result<int, string> {
                    Record(1)
                    if fail {
                        return .Failure("failed")
                    }
                    return .Ok(41)
                }

                func MoveNext(fail: bool) -> Result<int, string> {
                    {{resources}}
                    let value = 1 + Read(fail)?
                    return .Ok(value)
                }

                static func Check(fail: bool) -> bool {
                    let result = Probe().MoveNext(fail)
                    if fail {
                        return trace == {{expected}} && result is .Failure("failed")
                    }
                    return trace == {{expected}} && result is .Ok(42)
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        if (!protectedExit)
            options = options.WithRuntimeDisposalContract(new("System.Runtime", "System.IDisposable", UseExceptionHandling: false));
        var compilation = Compilation.Create("PropagationReturn", [SyntaxTree.ParseText(code)], references, options);
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Check")!.Invoke(null, [fail]));
    }
}
