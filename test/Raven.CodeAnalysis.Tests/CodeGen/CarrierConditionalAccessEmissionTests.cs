using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CarrierConditionalAccessEmissionTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNet_WideLocalSlotsPreserveReceiverAndSkipAbsentMembers(bool optional)
    {
        // Each access needs storage for the receiver, extracted case and payload.
        const int count = 90;
        var accesses = string.Join("\n", Enumerable.Repeat("_ = Read(present)?.Next()", count));
        var code = $$"""
            import System.*

            class Probe {
                private static var reads: int = 0
                private static var calls: int = 0

                private static func Read(present: bool) -> {{(optional ? "Optional<Probe>" : "Result<Probe, string>")}} {
                    reads += 1
                    if present {
                        return {{(optional ? ".Some(Probe())" : ".Ok(Probe())")}}
                    }
                    return {{(optional ? ".None" : ".Failure(\"missing\")")}}
                }

                private func Next() -> int {
                    calls += 1
                    return calls
                }

                static func Check(present: bool) -> bool {
                    reads = 0
                    calls = 0
                    {{accesses}}
                    let last = Read(present)?.Next()
                    if reads != {{count + 1}} {
                        return false
                    }
                    if present {
                        return calls == {{count + 1}} && last is {{(optional ? ".Some" : ".Ok")}}({{count + 1}})
                    }
                    return calls == 0 && last is {{(optional ? ".None" : ".Failure(\"missing\")")}}
                }
            }
            """;
        var references = TestMetadataReferences.DefaultWithRavenCore;
        var compilation = Compilation.Create("WideConditional", [SyntaxTree.ParseText(code)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        var check = loaded.Assembly.GetType("Probe")!.GetMethod("Check")!;
        Assert.Equal(true, check.Invoke(null, [true]));
        Assert.Equal(true, check.Invoke(null, [false]));
    }
}
