using System.Linq;

using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class ArrayVariancePolicyTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetArrayDowncastTestsRuntimeElementTypeAndPreservesIdentity()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Narrow(values: object[]) -> string[] => (string[])values
                static func TryNarrow(values: object[]) -> string[]? => values as string[]
            }
            """);
        var compilation = Compilation.Create("ArrayDowncast", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var narrow = probe.GetMethod("Narrow")!;
        var tryNarrow = probe.GetMethod("TryNarrow")!;
        string[] strings = ["item"];
        object[] objects = ["item"];
        Assert.Same(strings, narrow.Invoke(null, [strings]));
        Assert.Same(strings, tryNarrow.Invoke(null, [strings]));
        Assert.Null(tryNarrow.Invoke(null, [objects]));
        var failure = Assert.Throws<System.Reflection.TargetInvocationException>(() => narrow.Invoke(null, [objects]));
        Assert.IsType<InvalidCastException>(failure.InnerException);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ArrayNarrowingRequiresExplicitConversionAndCovariance(bool enabled)
    {
        var compilation = Compilation.Create("Variance", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, allowArrayCovariance: enabled));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var obj = compilation.GetSpecialType(SpecialType.System_Object);
        var strings = compilation.CreateArrayTypeSymbol(text);
        var objects = compilation.CreateArrayTypeSymbol(obj);
        var conversion = compilation.ClassifyConversion(objects, strings);
        Assert.Equal(enabled, conversion.IsExplicit);
        Assert.Equal(enabled, conversion.IsReference);
        Assert.False(conversion.IsImplicit);
        Assert.Equal(enabled, compilation.ClassifyConversion(
            compilation.CreateArrayTypeSymbol(objects), compilation.CreateArrayTypeSymbol(strings)).IsExplicit);
        Assert.False(compilation.ClassifyConversion(objects, compilation.CreateArrayTypeSymbol(text, fixedLength: 2)).Exists);
        Assert.False(compilation.ClassifyConversion(objects, compilation.CreateArrayTypeSymbol(text, rank: 2)).Exists);
        Assert.False(compilation.ClassifyConversion(objects,
            compilation.CreateArrayTypeSymbol(compilation.GetSpecialType(SpecialType.System_Int32))).Exists);
    }

    [Theory]
    [InlineData(true, "return values")]
    [InlineData(false, "return values")]
    [InlineData(true, "return (object[])values")]
    [InlineData(false, "return (object[])values")]
    [InlineData(true, "let result: object[] = values; return result")]
    [InlineData(false, "let result: object[] = values; return result")]
    [InlineData(true, "return Accept(values)")]
    [InlineData(false, "return Accept(values)")]
    public void ArrayConversions_RespectTargetPolicy(bool enabled, string body)
    {
        var source = $$"""
func Accept(values: object[]) -> object[] { return values }
func Convert(values: string[]) -> object[] { {{body}} }
""";
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, allowArrayCovariance: enabled)
            .WithRunAnalyzers(false).WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
        var compilation = Compilation.Create("array_policy", options)
            .AddSyntaxTrees(SyntaxTree.ParseText(source)).AddReferences(TestMetadataReferences.Default);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (enabled)
            Assert.Empty(errors);
        else
            Assert.NotEmpty(errors);
        var strings = compilation.CreateArrayTypeSymbol(compilation.GetSpecialType(SpecialType.System_String));
        var objects = compilation.CreateArrayTypeSymbol(compilation.GetSpecialType(SpecialType.System_Object));
        Assert.Equal(enabled, compilation.ClassifyConversion(strings, objects).Exists);
        Assert.True(compilation.ClassifyConversion(strings, strings).IsIdentity);
        Assert.Equal(enabled, compilation.ClassifyConversion(
            compilation.CreateArrayTypeSymbol(strings), compilation.CreateArrayTypeSymbol(objects)).Exists);
    }

    [Fact]
    public void ArrayCovariance_DefaultsToClrBehavior()
    {
        Assert.True(new CompilationOptions().AllowArrayCovariance);
        var options = new CompilationOptions().WithAllowArrayCovariance(false)
            .WithRuntimeIterationContract(null).WithRuntimePropagationContract(null)
            .WithMetadataImportOptions(null);
        Assert.False(options.AllowArrayCovariance);
    }
}
