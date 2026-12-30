using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class FrameworkProjectionQueryTests
{
    [Fact]
    public void DotNetProjectionQueriesRespectModeAndDistinguishTheAdapter()
    {
        MetadataReference[] references = [.. TestMetadataReferences.Default, CreateBridge()];
        var tree = SyntaxTree.ParseText("");
        var compilation = Compilation.Create("consumer", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var receiver = compilation.GetSpecialType(SpecialType.System_Int32);
        var method = Assert.Single(model.GetFrameworkProjectionMethods(receiver, "TryParse"));
        Assert.True(SemanticModel.IsFrameworkProjectionMethod(method));
        var projected = Assert.IsType<ProjectedMethodSymbol>(method);
        Assert.False(SemanticModel.IsFrameworkProjectionMethod(projected.AdapterMethod));
        Assert.Empty(model.GetFrameworkProjectionMethods(receiver, "tryparse"));

        var disabled = Compilation.Create("disabled", [tree], references,
            compilation.Options.WithFrameworkProjectionMode(FrameworkProjectionMode.None));
        Assert.Empty(disabled.GetSemanticModel(tree).GetFrameworkProjectionMethods(
            disabled.GetSpecialType(SpecialType.System_Int32), "TryParse"));
    }

    private static MetadataReference CreateBridge()
    {
        var marker = SyntaxTree.ParseText("""
            namespace System.Runtime.CompilerServices

            public class FrameworkProjectionAttribute : System.Attribute {
                init(id: string) {}
            }
            """);
        var adapter = SyntaxTree.ParseText("""
            namespace System

            import System.Runtime.CompilerServices.*

            public struct Optional<T> {}

            public extension Int32Extensions for Int32 {
                [FrameworkProjection("system.int32.tryparse.string.option.v1")]
                static func TryParse(input: string?) -> Optional<int> => default
            }
            """);
        var compilation = Compilation.Create("Raven.Core", [marker, adapter], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        return MetadataReference.CreateFromImage(image.ToArray());
    }
}
