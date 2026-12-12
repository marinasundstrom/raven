using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class WideTupleAccessTests
{
    [Theory]
    [InlineData(8)]
    [InlineData(15)]
    public void DotNet_WritingNestedFieldUpdatesOriginalTuple(int width)
    {
        var items = string.Join(", ", Enumerable.Range(1, width).Select(i => $"v{i}: {i}"));
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Run() -> int {
                    var values = ({{items}})
                    values.v{{width}} = 41
                    return values.v1 + values.v{{width}}
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("WideTupleAccess", [tree], references,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        Assert.Equal(42, loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, null));
    }
}
