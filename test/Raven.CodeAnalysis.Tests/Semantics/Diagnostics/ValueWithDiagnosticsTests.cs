using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ValueWithDiagnosticsTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("val Number: int => 1", "RAV0200")]
    [InlineData("var Number: int { get; private set; }", "RAV0200")]
    [InlineData("readonly field Number: int", "RAV0191")]
    [InlineData("static var Number: int { get; set; }", "RAV0117")]
    public void ValueCopyRequiresWritableInstanceMembers(string member, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            struct Item { {{member}} }
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = Compilation.Create("InvalidValueCopy", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, diagnostic => diagnostic.Id == expected);
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id is "RAV0103" or "RAV0240");
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClr_WithHostReferences_BindsOrdinaryStructValueCopy()
    {
        var tree = SyntaxTree.ParseText("""
            struct Item(var Number: int)
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = Compilation.Create("NativeValueCopy", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var expression = tree.GetRoot().DescendantNodes().OfType<WithExpressionSyntax>().Single();
        Assert.Equal("Item", model.GetTypeInfo(expression).Type?.Name);
    }
}
