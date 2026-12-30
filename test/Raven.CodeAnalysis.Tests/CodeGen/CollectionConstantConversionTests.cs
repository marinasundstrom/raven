using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CollectionConstantConversionTests
{
    [Theory]
    [InlineData("byte[]")]
    [InlineData("List<byte>")]
    [InlineData("IEnumerable<byte>")]
    [InlineData("Span<byte>")]
    [InlineData("ReadOnlySpan<byte>")]
    [InlineData("ImmutableArray<byte>")]
    public void TargetedElementsPreserveConstantConversionsAtRuntime(string target)
    {
        var source = $$"""
            import System.*
            import System.Collections.Generic.*
            import System.Collections.Immutable.*
            import System.Linq.*

            class Probe {
                static func Read() -> byte[] {
                    const Value: int = 0xb0
                    let items: {{target}} = [0, Value, 255]
                    return items.ToArray()
                }
            }
            """;

        Assert.Equal(new byte[] { 0, 176, 255 }, EmitAndRead(source));
    }

    [Fact]
    public void ReadonlyFieldInitializerPreservesHexadecimalConstantBytes()
    {
        const string source = """
            class Probe {
                private static readonly field Data: byte[] = [0xb0, 0x3f, 0xff]
                static func Read() -> byte[] => Data
            }
            """;

        Assert.Equal(new byte[] { 176, 63, 255 }, EmitAndRead(source));
    }

    [Theory]
    [InlineData("byte[]")]
    [InlineData("List<byte>")]
    [InlineData("IEnumerable<byte>")]
    [InlineData("Span<byte>")]
    [InlineData("ReadOnlySpan<byte>")]
    [InlineData("ImmutableArray<byte>")]
    public void TargetedElementsRejectOutOfRangeAndNonconstantIntegers(string target)
    {
        foreach (var element in new[] { "-1", "256", "value", "...values" })
        {
            var source = $$"""
                import System.*
                import System.Collections.Generic.*
                import System.Collections.Immutable.*

                class Probe {
                    static func Read(value: int, values: int[]) {
                        let items: {{target}} = [{{element}}]
                    }
                }
                """;
            var compilation = Create(source);
            Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        }
    }

    private static byte[] EmitAndRead(string source)
    {
        var compilation = Create(source);
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(System.Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, TestMetadataReferences.Default);
        return Assert.IsType<byte[]>(loaded.Assembly.GetType("Probe", true)!.GetMethod("Read")!.Invoke(null, null));
    }

    private static Compilation Create(string source) => Compilation.Create(
        "CollectionConstants",
        [SyntaxTree.ParseText(source)],
        TestMetadataReferences.Default,
        new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
