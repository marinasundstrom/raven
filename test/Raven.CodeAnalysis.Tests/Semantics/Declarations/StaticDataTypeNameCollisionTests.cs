using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class StaticDataTypeNameCollisionTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNetSameTypedProperty_SelectsStaticData(bool field, bool diagnosticsFirst)
        => Verify(field, diagnosticsFirst, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrSameTypedProperty_WithHostReferences_SelectsStaticData(bool field)
        => Verify(field, false, TargetPlatform.NeoCLR);

    [Fact]
    [Trait("Target", "Shared")]
    public void DifferentlyTypedProperty_RetainsInstanceMeaning()
    {
        var tree = SyntaxTree.ParseText("""
            class Setting { static val Default: int => 7 }
            class Other { val Default: int => 9 }
            class Options {
                val Setting: Other { get; }
                func Pick() -> int => Setting.Default
            }
            """);
        var compilation = Compilation.Create("DifferentTypeCollision", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var access = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        Assert.IsAssignableFrom<PropertySymbol>(model.GetSymbolInfo(access.Expression).Symbol);
        var symbol = Assert.IsAssignableFrom<PropertySymbol>(model.GetSymbolInfo(access).Symbol);
        Assert.False(symbol.IsStatic);
        Assert.Equal("Other", symbol.ContainingType!.Name);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static void Verify(bool field, bool diagnosticsFirst, TargetPlatform target)
    {
        var member = field ? "static readonly field Default: int = 7" : "static val Default: int => 7";
        var tree = SyntaxTree.ParseText($$"""
            class Setting { {{member}} }
            class Options {
                val Setting: Setting { get; }
                func Pick() -> int => Setting.Default
            }
            """);
        var compilation = Compilation.Create("StaticDataCollision", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var access = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(access.Expression).Symbol);
        var symbol = model.GetSymbolInfo(access).Symbol;
        Assert.NotNull(symbol);
        Assert.True(symbol.IsStatic);
        Assert.Equal("Default", symbol.Name);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
