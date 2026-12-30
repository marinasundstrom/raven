using System.Xml.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableUserDefinedConversionTests
{
    [Fact]
    public void NullableReferencesRetainImplicitOperatorForReturnsAndArguments()
    {
        var tree = SyntaxTree.ParseText("""
            class Label {
                static func implicit(value: Label) -> string => "translated"
            }

            static class Probe {
                static func Convert(value: Label?) -> string? => value

                static func Pass(value: Label?) -> bool => !string.IsNullOrWhiteSpace(value)
            }
            """);
        var compilation = Compilation.Create("NullableImplicitConversion", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var convert = compilation.GetTypeByMetadataName("Probe")!.GetMembers("Convert").OfType<MethodSymbol>().Single();
        var conversion = compilation.ClassifyConversion(convert.Parameters[0].Type, convert.ReturnType);
        Assert.True(conversion.IsUserDefined && conversion.IsImplicit);
        Assert.False(conversion.IsLifted);
        Assert.Equal("op_Implicit", conversion.MethodSymbol!.Name);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var label = Activator.CreateInstance(loaded.Assembly.GetType("Label")!);
        foreach (var value in new[] { label, null })
        {
            Assert.Equal("translated", probe.GetMethod("Convert")!.Invoke(null, [value]));
            Assert.Equal(true, probe.GetMethod("Pass")!.Invoke(null, [value]));
        }
    }

    [Fact]
    public void NullableXmlAttributeCastUsesImportedOperatorForValueAndNull()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Xml.Linq.*
            class Probe {
                static func Convert(value: XAttribute?) -> string? => (string?)value
            }
            """);
        var compilation = Compilation.Create("NullableXmlConversion", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var cast = tree.GetRoot().DescendantNodes().OfType<CastExpressionSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var conversion = compilation.ClassifyConversion(model.GetTypeInfo(cast.Expression).Type!, model.GetTypeInfo(cast).Type!);
        Assert.True(conversion.IsUserDefined);
        Assert.False(conversion.IsImplicit);
        Assert.False(conversion.IsLifted);
        Assert.Equal("op_Explicit", conversion.MethodSymbol!.Name);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Convert")!;
        var attribute = new XAttribute("name", "Example");
        Assert.Equal((string?)attribute, method.Invoke(null, [attribute]));
        Assert.Null(method.Invoke(null, new object?[] { null }));
    }
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NullableOperatorsAreDiscoveredOnEitherDeclarationAndReceiveNull(bool destinationOwned)
    {
        var declaration = "static func explicit(value: Source?) -> Destination? => Destination()";
        var tree = SyntaxTree.ParseText($$"""
            class Source { {{(destinationOwned ? "" : declaration)}} }
            class Destination { {{(destinationOwned ? declaration : "")}} }
            class Probe { static func Convert(value: Source?) -> Destination? => (Destination?)value }
            """);
        var compilation = Compilation.Create("NullableSourceConversion", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Convert")!;
        Assert.Equal("Destination", method.Invoke(null, new object?[] { null })!.GetType().Name);
    }

}
