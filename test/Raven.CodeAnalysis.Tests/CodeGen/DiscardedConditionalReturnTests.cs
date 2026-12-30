using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DiscardedConditionalReturnTests
{
    [Theory]
    [InlineData("if flag { return 1 } else { return 2 }", true, 1)]
    [InlineData("if flag { return 1 } else { return 2 }", false, 2)]
    [InlineData("if let captured: int = value { return captured } else { return 2 }", true, 7)]
    [InlineData("if let captured: int = value { return captured } else { return 2 }", false, 2)]
    public void MatchArmConditionalReturnsFromBothBranches(string conditional, bool flag, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Runner {
                static func Compute(ch: char, flag: bool, value: int?) -> int {
                    if ch != 'x' {
                        match ch {
                            'a' => { {{conditional}} }
                            _ => { return 3 }
                        }
                    } else {
                        return 4
                    }
                }
            }
            """);
        var compilation = Compilation.Create("ConditionalReturn", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Runner")!.GetMethod("Compute")!;
        Assert.Equal(expected, method.Invoke(null, ['a', flag, flag ? (int?)7 : null]));
        Assert.Equal(3, method.Invoke(null, ['b', flag, null]));
        Assert.Equal(4, method.Invoke(null, ['x', flag, null]));
    }
}
