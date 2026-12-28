using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ObjectCreationArgumentTests
{
    [Theory]
    [InlineData("ref", "items")]
    [InlineData("out", "items")]
    [InlineData("ref", "[...items]")]
    [InlineData("out", "[...items]")]
    public void GenericConstructorWritesThroughCallerStorage(string modifier, string values)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Writer<T> {
                init({{modifier}} destination: T, values: T[]) {
                    destination = values[0]
                }
            }

            class Probe {
                static func Run() -> int {
                    var n = 0
                    let items: int[] = [42]
                    let writer = Writer<int>({{modifier}} n, {{values}})
                    return n
                }
            }
            """);
        var compilation = Compilation.Create("ConstructorArguments", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
