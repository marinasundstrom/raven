using System.Runtime.Loader;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class SubstitutedReferenceConstructorTests
{
    [Theory]
    [InlineData("let", "ReadOnlySpan<int>(in value)")]
    [InlineData("var", "Span<int>(ref value)")]
    public void DotNet_ConstructedSpanBorrowsLocal(string binding, string construction)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*

            public static class Borrow {
                static func Read() -> int {
                    {{binding}} value: int = 42
                    let span = {{construction}}
                    return span[0]
                }
            }
            """);
        var framework = TargetFrameworkResolver.ResolveVersion("net11.0");
        var references = TargetFrameworkResolver.GetReferenceAssemblies(framework)
            .Select(MetadataReference.CreateFromFile).ToArray();
        var compilation = Compilation.Create("BorrowTest", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var context = new AssemblyLoadContext("BorrowTest", isCollectible: true);
        try
        {
            image.Position = 0;
            var type = context.LoadFromStream(image).GetType("Borrow", throwOnError: true)!;
            var read = type.GetMethod("Read")!.CreateDelegate<Func<int>>();
            Assert.Equal(42, read());
        }
        finally
        {
            context.Unload();
        }
    }
}
