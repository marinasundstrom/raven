using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class EnumMatchFallbackExecutionTests
{
    [Fact]
    public void DotNet_UnnamedEnumValueReachesDefensiveFallback()
    {
        var tree = SyntaxTree.ParseText("""
            enum Color { Red, Blue }
            class Probe {
                static func Describe(color: Color) -> int {
                    return match color {
                        .Red => 1
                        .Blue => 2
                        _ => -1
                    }
                }
            }
            """);
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
            .Select(path => MetadataReference.CreateFromFile(path)).ToArray();
        var compilation = Compilation.Create("EnumFallback", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithFrameworkProjectionMode(FrameworkProjectionMode.None));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        Assert.DoesNotContain(result.Diagnostics, diagnostic => diagnostic.Id == "RAV2103");
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var describe = loaded.Assembly.GetType("Probe")!.GetMethod("Describe")!;
        var color = loaded.Assembly.GetType("Color")!;
        Assert.Equal(1, describe.Invoke(null, [Enum.ToObject(color, 0)]));
        Assert.Equal(2, describe.Invoke(null, [Enum.ToObject(color, 1)]));
        Assert.Equal(-1, describe.Invoke(null, [Enum.ToObject(color, 999)]));
    }
}
