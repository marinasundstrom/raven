using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ReferenceIdentityComparisonTests
{
    [Theory]
    [InlineData("==", false)]
    [InlineData("==", true)]
    [InlineData("!=", false)]
    [InlineData("!=", true)]
    public void NullableObjectAndDBNullCompareByIdentity(string op, bool reverse)
    {
        var expression = reverse ? $"DBNull.Value {op} value" : $"value {op} DBNull.Value";
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            public class Probe {
                static func Compare(value: object?) -> bool => {{expression}}
            }
            """);
        var compilation = Compilation.Create("ReferenceIdentity", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Compare")!;
        foreach (var value in new object?[] { null, DBNull.Value, new object() })
        {
            var equal = ReferenceEquals(value, DBNull.Value);
            Assert.Equal(op == "==" ? equal : !equal, method.Invoke(null, [value]));
        }
    }
}
