using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ConversionExpressionTests
{
    [Theory]
    [InlineData("(string)F", "RAV2201")]
    [InlineData("(int)(F)", "RAV2201")]
    [InlineData("F as string", "RAV2201")]
    [InlineData("(Func<int, string>)F", "RAV2203")]
    public void DotNet_MethodGroupConversion_RequiresCompatibleSignature(string expression, string id)
    {
        var compilation = Create($$"""
            static func F(x: int) -> int => x
            static func Run() -> () {
                let value = {{expression}}
            }
            """);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(id, error.Id);

        var tree = compilation.SyntaxTrees.Single();
        var conversion = tree.GetRoot().DescendantNodes().OfType<ExpressionSyntax>()
            .Single(node => node is CastExpressionSyntax or AsExpressionSyntax);
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(conversion).Type;
        Assert.NotNull(type);
        if (id == "RAV2203")
        {
            Assert.Equal(TypeKind.Delegate, type.TypeKind);
        }
        else
        {
            Assert.Equal(expression.StartsWith("(int)", StringComparison.Ordinal)
                ? SpecialType.System_Int32 : SpecialType.System_String, type.GetNonNullableType().SpecialType);
            Assert.Equal(conversion is AsExpressionSyntax, type.IsNullable);
        }
    }

    [Fact]
    public void DotNet_ExplicitCast_SelectsOverloadByDelegateSignature()
    {
        var compilation = Create("""
            static func F(x: int) -> int => x + 1
            static func F(x: string) -> string => x
            static func Run() -> int {
                let callback = (Func<int, int>)F
                return callback(41)
            }
            """);
        Assert.Equal(42, Run(compilation));
    }

    [Theory]
    [InlineData("string")]
    [InlineData("string?")]
    public void DotNet_AsExpression_NullLiteralProducesNull(string type)
    {
        var compilation = Create($"static func Run() -> string? => null as {type}");
        Assert.Null(Run(compilation));
    }

    private static Compilation Create(string members) =>
        Compilation.Create("ConversionExamples", [SyntaxTree.ParseText($"import System.*\nclass Probe {{\n{members}\n}}")],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    private static object? Run(Compilation compilation)
    {
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        return loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null);
    }
}
