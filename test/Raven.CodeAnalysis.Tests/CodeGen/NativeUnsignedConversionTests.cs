using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class NativeUnsignedConversionTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("-1")]
    [InlineData("other")]
    public void DotNet_SignedOperandsRequireExplicitConversion(string operand)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Compare(value: nuint, other: int) -> bool => value == {{operand}}
            }
            """);
        var compilation = Compilation.Create("SignedComparison", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0024");
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("value == 0")]
    [InlineData("0 == value")]
    [InlineData("value == (nuint)0")]
    [InlineData("value == UIntPtr.Zero")]
    [InlineData("value == Zero")]
    [InlineData("value == TypedZero()")]
    public void DotNet_ZeroComparisonMatchesCSharp(string comparison)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*

            class Probe {
                const Zero: int = 0

                static func TypedZero() -> nuint => 0

                static func IsZero(value: nuint) -> bool => {{comparison}}
            }
            """);
        var compilation = Compilation.Create("UnsignedZero", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("IsZero")!;
        foreach (nuint value in new nuint[] { 0, 1, nuint.MaxValue })
            Assert.Equal(value == 0, method.Invoke(null, [value]));
    }
}
