using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class MultilineInterpolationTests
{
    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    public void DotNet_LiteralControlCharactersSurviveIndentationAndFormatting(string newline)
    {
        const string literal = "\u0001\u0002\u00011\u0002";
        var source = string.Join(newline, new[]
        {
            "class Example {",
            "    static func Render(value: int) -> string => \"\"\"",
            "        " + literal + "${value,4:D3}",
            "          ${value + 1}${value + 2}",
            "        \"\"\"",
            "}"
        });
        var compilation = Compilation.Create("MultilineInterpolation", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var render = loaded.Assembly.GetType("Example")!.GetMethod("Render")!;
        Assert.Equal(literal + " 042\n  4344", render.Invoke(null, [42]));
    }
}
