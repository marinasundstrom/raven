using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class PartialDeconstructTests
{
    [Theory]
    [InlineData("class", true)]
    [InlineData("class", false)]
    [InlineData("record", true)]
    [InlineData("record", false)]
    [InlineData("struct", true)]
    [InlineData("struct", false)]
    [InlineData("record struct", true)]
    [InlineData("record struct", false)]
    public void DeclaredMethodInAnotherPartReplacesPositionalMethod(string kind, bool primaryFirst)
    {
        var primary = SyntaxTree.ParseText($"partial {kind} Item(val Value: int) {{ }}");
        var other = SyntaxTree.ParseText($$"""
            partial {{kind}} Item {
                func Deconstruct(out result: int) {
                    result = Value + 1
                }
            }
            """);
        var compilation = Compilation.Create("Parts", primaryFirst ? [primary, other] : [other, primary],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var owner = compilation.GetTypeByMetadataName("Item")!;
        var method = Assert.Single(owner.GetMembers("Deconstruct").OfType<MethodSymbol>());
        Assert.Equal("result", Assert.Single(method.Parameters).Name);
        Assert.Same(other, Assert.Single(method.DeclaringSyntaxReferences).SyntaxTree);
    }

    [Fact]
    public void TwoDeclaredMethodsStillConflict()
    {
        var primary = SyntaxTree.ParseText("partial class Item(val Value: int) { }");
        var first = SyntaxTree.ParseText("partial class Item { func Deconstruct(out result: int) { result = 1 } }");
        var second = SyntaxTree.ParseText("partial class Item { func Deconstruct(out result: int) { result = 2 } }");
        var compilation = Compilation.Create("Parts", [primary, first, second],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        Assert.Single(compilation.GetDiagnostics(), d => d.Id == "RAV0111");
    }

    [Fact]
    public void OverloadInAnotherPartRetainsPositionalMethod()
    {
        var primary = SyntaxTree.ParseText("partial class Item(val Value: int) { }");
        var other = SyntaxTree.ParseText("partial class Item { func Deconstruct(out text: string) { text = \"item\" } }");
        var compilation = Compilation.Create("Parts", [primary, other],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var methods = compilation.GetTypeByMetadataName("Item")!.GetMembers("Deconstruct").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, methods.Length);
        Assert.Single(methods, m => m.DeclaringSyntaxReferences.IsEmpty);
    }
}
