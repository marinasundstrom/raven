using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NameOfPatternCodeGenTests
{
    [Fact]
    public void NameOfConstantsParticipateInIsAndMatchPatterns()
    {
        const string source = """
            class Probe {
                static func IsName(value: string) -> bool => value is nameof(System.String) or "Other"
                static func Classify(value: string) -> int => match value {
                    nameof(System.String) => 1
                    "Other" => 2
                    _ => 0
                }
            }
            """;
        var compilation = Compilation.Create("NameOfPatterns", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var type = loaded.Assembly.GetType("Probe")!;
        foreach (var (value, expected) in new[] { ("String", 1), ("Other", 2), ("Missing", 0) })
        {
            Assert.Equal(expected != 0, type.GetMethod("IsName")!.Invoke(null, [value]));
            Assert.Equal(expected, type.GetMethod("Classify")!.Invoke(null, [value]));
        }
    }
}
