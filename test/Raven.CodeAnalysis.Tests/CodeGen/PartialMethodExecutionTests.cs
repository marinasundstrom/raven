using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class PartialMethodExecutionTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNet_GenericPartialMethodUsesImplementationScope(bool implementationFirst)
    {
        var definition = SyntaxTree.ParseText("partial class C { partial func Echo<U>(item: U) -> U; }");
        var implementation = SyntaxTree.ParseText("""
            partial class C {
                partial func Echo<T>(item: T) -> T {
                    let result: T = item
                    return result
                }
            }
            """);
        SyntaxTree[] trees = implementationFirst ? [implementation, definition] : [definition, implementation];
        var compilation = Compilation.Create("PartialExecution", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("; ", result.Diagnostics));
        var type = Assembly.Load(image.ToArray()).GetType("C")!;
        var method = type.GetMethod("Echo")!.MakeGenericMethod(typeof(int));
        Assert.Equal(42, method.Invoke(Activator.CreateInstance(type), [42]));
    }
}
