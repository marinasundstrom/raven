using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ConstantReturnConversionTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("0", false)]
    [InlineData("255", false)]
    [InlineData("128 + 127", false)]
    [InlineData("value", true)]
    [InlineData("256", true)]
    [InlineData("-1", true)]
    public void DotNet_ByteReturnRequiresInRangeConstant(string expression, bool rejected)
        => Verify(TargetPlatform.DotNet, expression, rejected);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("0", false)]
    [InlineData("255", false)]
    [InlineData("128 + 127", false)]
    [InlineData("value", true)]
    [InlineData("256", true)]
    [InlineData("-1", true)]
    public void NeoClr_ByteReturnRequiresInRangeConstant(string expression, bool rejected)
        => Verify(TargetPlatform.NeoCLR, expression, rejected);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("class Probe { static func Read() -> byte => 255 }")]
    [InlineData("class Probe { static val Value: byte { get { return 255 } } }")]
    [InlineData("class Probe { static func Read() -> byte { func Inner() -> byte => 255; return Inner() } }")]
    [InlineData("class Probe { static func Read() -> byte { let read: () -> byte = func() -> byte { return 255 }; return read() } }")]
    [InlineData("class Probe { static async func Read() -> System.Threading.Tasks.Task<byte> { return 255 } }")]
    public void DotNet_ConstantReturnsWorkInAdjacentCallableForms(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("ReturnForms", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_ConstantReturnExecutesWithByteMetadata()
    {
        var tree = SyntaxTree.ParseText("class Probe { static func Read() -> byte { return 255 } }");
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("ByteReturnRuntime", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var method = loaded.Assembly.GetType("Probe", true)!.GetMethod("Read")!;
        Assert.Equal(typeof(byte), method.ReturnType);
        Assert.Equal((byte)255, Assert.IsType<byte>(method.Invoke(null, null)));
    }

    private static void Verify(TargetPlatform target, string expression, bool rejected)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static func Read(value: int) -> byte {{ return {expression} }} }}");
        var compilation = Compilation.Create("ByteReturn", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var errors = compilation.GetSemanticModel(tree).GetDiagnostics()
            .Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (rejected)
            Assert.NotEmpty(errors);
        else
            Assert.Empty(errors);
    }
}
