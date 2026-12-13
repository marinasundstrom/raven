using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class AwaitForFactoryDefaultTests
{
    private const string Provider = """
            import System.Threading.Tasks.*

            public class Items {
                func GetAsyncEnumerator(start: int = 41, enabled: bool = true) -> Cursor {
                    return Cursor(if enabled { start } else { -1 })
                }
            }

            public class Cursor(val Current: int) {
                private var first: bool = true

                func MoveNextAsync() -> Task<bool> {
                    let result = first
                    first = false
                    return Task.FromResult(result)
                }
            }
            """;

    private const string Consumer = """
            import System.Threading.Tasks.*

            public static class Probe {
                static async func Run() -> Task<int> {
                    var total = 1
                    await for item in Items() {
                        total += item
                    }
                    return total
                }
            }
            """;

    [Fact]
    public void ImportedFactoryDefaultsSurviveMetadataRoundTrip()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var provider = Compilation.Create("AsyncSource", [SyntaxTree.ParseText(Provider)], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var emitted = provider.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        var syntax = SyntaxTree.ParseText(Consumer);
        var consumer = Compilation.Create("AsyncConsumer", [syntax],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(image.ToArray())], options);
        Assert.DoesNotContain(consumer.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var loop = syntax.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var bound = Assert.IsType<BoundForStatement>(consumer.GetSemanticModel(syntax).GetBoundNode(loop));
        Assert.Collection(bound.Iteration.FactoryArguments,
            value => Assert.Equal(41, Assert.IsType<BoundLiteralExpression>(value).Value),
            value => Assert.Equal(true, Assert.IsType<BoundLiteralExpression>(value).Value));
    }

    [Fact]
    public async Task AwaitForPassesDeclaredFactoryDefaults()
    {
        var syntax = SyntaxTree.ParseText(Provider);
        var consumer = SyntaxTree.ParseText(Consumer);
        var compilation = Compilation.Create("AwaitForDefaults", [syntax, consumer], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        var result = (Task<int>)run.Invoke(null, null)!;
        Assert.Equal(42, await result.WaitAsync(TimeSpan.FromSeconds(10)));
    }
}
