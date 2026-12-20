using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class PartialPropertyExecutionTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNet_PartialPropertyUsesImplementationBodiesAndOneField(bool implementationFirst)
    {
        var definition = SyntaxTree.ParseText("partial class C { partial var Value: int { get; set; } }");
        var implementation = SyntaxTree.ParseText("""
            partial class C {
                partial var Value: int {
                    get => field + 1
                    set => field = value * 2
                }
            }
            """);
        SyntaxTree[] trees = implementationFirst ? [implementation, definition] : [definition, implementation];
        var compilation = Compilation.Create("PartialPropertyExecution", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var type = Assembly.Load(image.ToArray()).GetType("C")!;
        Assert.Single(type.GetFields(BindingFlags.Instance | BindingFlags.NonPublic));
        var instance = Activator.CreateInstance(type);
        var property = type.GetProperty("Value")!;
        property.SetValue(instance, 20);
        Assert.Equal(41, property.GetValue(instance));
    }
}
