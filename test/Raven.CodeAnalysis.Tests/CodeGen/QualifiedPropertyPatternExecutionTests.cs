using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class QualifiedPropertyPatternExecutionTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void QualifiedPropertyPatternInIfMatchesValueAndNegation(bool negated)
    {
        var tree = SyntaxTree.ParseText($$"""
            namespace Example
            class Item(val Value: string?) {}
            class Probe {
                static func Check(value: object) -> bool {
                    if value is {{(negated ? "not " : "")}}Example.Item { Value: not null } {
                        return true
                    }
                    return false
                }
            }
            """);
        var compilation = Compilation.Create("QualifiedPatternExecution", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("; ", result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var item = assembly.GetType("Example.Item")!;
        var method = assembly.GetType("Example.Probe")!.GetMethod("Check")!;
        var present = Activator.CreateInstance(item, new object?[] { "value" });
        var absent = Activator.CreateInstance(item, new object?[] { null });
        Assert.Equal(!negated, method.Invoke(null, [present]));
        Assert.Equal(negated, method.Invoke(null, [absent]));
        Assert.Equal(negated, method.Invoke(null, [new object()]));
    }
}
