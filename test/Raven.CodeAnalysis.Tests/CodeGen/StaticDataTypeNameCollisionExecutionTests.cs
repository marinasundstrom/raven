using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class StaticDataTypeNameCollisionExecutionTests
{
    [Theory]
    [InlineData("static val Default: int => 7")]
    [InlineData("static readonly field Default: int = 7")]
    public void StaticData_DoesNotEvaluateSameTypedProperty(string member)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Setting { {{member}} }
            class Options {
                var Reads: int
                val Setting: Setting {
                    get { Reads++; throw System.InvalidOperationException() }
                }
                func Pick() -> int => Setting.Default
            }
            """);
        var compilation = Compilation.Create("StaticDataExecution", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("; ", result.Diagnostics));
        var type = Assembly.Load(image.ToArray()).GetType("Options")!;
        var instance = Activator.CreateInstance(type);
        Assert.Equal(7, type.GetMethod("Pick")!.Invoke(instance, null));
        Assert.Equal(0, type.GetProperty("Reads")!.GetValue(instance));
    }
}
