using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class TupleValueEmissionTests
{
    [Theory]
    [InlineData("Read([...Items()])", 2)]
    [InlineData("Read([for x in Items() => x])", 8)]
    [InlineData("Read([...Sequence()])", 15)]
    [InlineData("{ if stop { return trace }; 40 }", 2, true)]
    public void TupleElementsRespectEvaluationOrderAcrossProtectedRegionsAndReturns(string expression, int width, bool earlyExit = false)
    {
        var middle = string.Concat(Enumerable.Repeat("0, ", width - 2));
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                private static var trace: int = 0

                static func First() -> int {
                    trace = trace * 10 + 1
                    return 2
                }

                static func Items() -> int[] {
                    trace = trace * 10 + 2
                    return [40]
                }

                static func Sequence() -> System.Collections.Generic.IEnumerable<int> => Items()

                static func Read(values: int[]) -> int => values[0]

                static func Run(stop: bool) -> int {
                    trace = 0
                    let pair = (first: First(), {{middle}}last: {{expression}})
                    return trace * 100 + pair.first + pair.last
                }
            }
            """);
        var compilation = Compilation.Create("TupleValues", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!;
        Assert.Equal(earlyExit ? 142 : 1242, run.Invoke(null, [false]));
        Assert.Equal(earlyExit ? 1 : 1242, run.Invoke(null, [true]));
    }
}
