using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NestedOwnerInferenceExecutionTests
{
    [Fact]
    public void InfersElementTypeFromImmutableArrayBuilderInsideDictionary()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*
            import System.Collections.Immutable.*

            class Probe {
                static func First<T>(values: Dictionary<string, ImmutableArray<T>.Builder>) -> T {
                    return values["answer"][0]
                }

                static func Run() -> int {
                    let values = Dictionary<string, ImmutableArray<int>.Builder>()
                    let builder = ImmutableArray.CreateBuilder<int>()
                    builder.Add(42)
                    values.Add("answer", builder)
                    let result = First(values)
                    return result
                }
            }
            """);
        var compilation = Compilation.Create("NestedOwnerInference", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
