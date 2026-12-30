using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class InstanceReceiverBindingTests
{
    [Theory]
    [InlineData("field Offset: int = 1")]
    [InlineData("val Offset: int => 1")]
    public void DotNet_MethodGroupRetainsDerivedReceiverForInheritedMembers(string member)
    {
        var source = $$"""
            open class Parent {
                {{member}}
                virtual func Read() -> int => 40
            }

            class Child : Parent {
                override func Read() -> int => 99
                func Add() -> int => base.Read() + Offset

                func Run() -> int {
                    let read: () -> int = Add
                    return read() + self.Offset
                }
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("InstanceReceiver", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var child = loaded.Assembly.GetType("Child", throwOnError: true)!;
        Assert.Equal(42, child.GetMethod("Run")!.Invoke(Activator.CreateInstance(child), null));
    }
}
