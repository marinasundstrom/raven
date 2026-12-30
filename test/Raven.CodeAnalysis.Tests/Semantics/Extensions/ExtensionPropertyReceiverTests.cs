using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ExtensionPropertyReceiverTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("Size")]
    [InlineData("self.Size")]
    public void DotNetSiblingPropertyUsesCurrentReceiver(string access)
    {
        var compilation = Compile($$"""
            public extension TextInfo for string {
                val Size: int => self.Length

                val Twice: int => {{access}} * 2
            }
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var container = Assembly.Load(image.ToArray()).GetType("TextInfo", throwOnError: true)!;
        Assert.Equal(6, container.GetMethod("get_Twice")!.Invoke(null, ["abc"]));
    }

    [Fact, Trait("Target", "Shared")]
    public void StaticMemberCannotReadAnInstanceExtensionProperty()
    {
        var compilation = Compile("""
            public extension TextInfo for string {
                val Size: int => self.Length

                static func Read() -> int => Size
            }
            """);
        Assert.Contains(compilation.GetDiagnostics(),
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.SelfNotAvailableInStaticContext);
    }

    private static Compilation Compile(string source)
        => Compilation.Create("extension_receiver", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
