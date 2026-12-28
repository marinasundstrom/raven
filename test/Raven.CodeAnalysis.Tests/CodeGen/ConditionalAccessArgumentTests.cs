using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ConditionalAccessArgumentTests
{
    [Theory]
    [InlineData("Receiver(value)?.Read([...Items()])")]
    [InlineData("Receiver(value)?.Read([for x in Items() => x])")]
    [InlineData("Receiver(value)?.Next()?.Read([...Items()])")]
    [InlineData("Receiver(value)?.Read({ Items() })")]
    public void ConditionalCallEvaluatesHoistedArgumentsOnlyOnThePresentBranch(string call)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                private static var trace: int = 0

                static func Receiver(value: Probe?) -> Probe? {
                    trace = trace * 10 + 1
                    return value
                }

                static func Items() -> int[] {
                    trace = trace * 10 + 2
                    return [42]
                }

                func Next() -> Probe? => self

                func Read(items: int[]) -> int {
                    trace = trace * 10 + 3
                    return items[0]
                }

                static func Run(value: Probe?) -> int {
                    trace = 0
                    let result = {{call}} ?? 0
                    return trace * 100 + result
                }

                static func Discard(value: Probe?) -> int {
                    trace = 0
                    {{call}}
                    return trace
                }
            }
            """);
        var compilation = Compilation.Create("ConditionalArguments", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe", true)!;
        var instance = Activator.CreateInstance(probe);
        var run = probe.GetMethod("Run")!;
        var discard = probe.GetMethod("Discard")!;
        Assert.Equal(100, run.Invoke(null, [null]));
        Assert.Equal(12342, run.Invoke(null, [instance]));
        Assert.Equal(1, discard.Invoke(null, [null]));
        Assert.Equal(123, discard.Invoke(null, [instance]));
    }
}
