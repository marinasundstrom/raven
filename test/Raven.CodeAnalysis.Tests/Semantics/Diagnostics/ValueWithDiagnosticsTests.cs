using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ValueWithDiagnosticsTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("val Number: int => 1", "RAV0200")]
    [InlineData("var Number: int { get; private set; }", "RAV0200")]
    [InlineData("readonly field Number: int", "RAV0191")]
    public void RecordCloneRequiresWritableInstanceMembers(string member, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            record class Item(Id: int) {
                {{member}}
            }
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = Compilation.Create("RecordClone", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expected, error.Id);
    }

    [Fact, Trait("Target", "Shared")]
    public void WithValueCannotAssignAnUnrelatedInitOnlyProperty()
    {
        var tree = SyntaxTree.ParseText("""
            class Other {
                val Value: int { get; init; }
            }
            record class Item(Number: int)
            func Consume(value: unit) -> int => 1
            func Change(item: Item, other: Other) -> Item =>
                item with { Number = Consume(other.Value = 2) }
            """);
        var compilation = Compilation.Create("WithValue", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0200");
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("record class Item(Number: int)")]
    [InlineData("struct Item(var Number: int)")]
    [InlineData("class Item { val Number: int => 1\n func WithNumber(value: int) -> Item => self }")]
    public void WithLabelResolvesToUpdatedMember(string declaration)
    {
        var tree = SyntaxTree.ParseText($$"""
            {{declaration}}
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = Compilation.Create("WithLabel", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var label = Assert.Single(tree.GetRoot().DescendantNodes().OfType<WithAssignmentSyntax>()).Name;
        var member = compilation.GetSemanticModel(tree).GetSymbolInfo(label).Symbol;
        Assert.Equal("Number", member?.Name);
        Assert.Equal("Item", member?.ContainingType?.Name);
    }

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

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("val Number: int => 1", "RAV0200")]
    [InlineData("var Number: int { get; private set; }", "RAV0200")]
    [InlineData("readonly field Number: int", "RAV0191")]
    [InlineData("static var Number: int { get; set; }", "RAV0117")]
    public void CloneFallbackRequiresWritableInstanceMembers(string member, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Item {
                {{member}}
                func Clone() -> Item => Item()
            }
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = Compilation.Create("InvalidClone", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, diagnostic => diagnostic.Id == expected);
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Id is "RAV0103" or "RAV0240");
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("func Update(number: int) -> Item => Item(number)")]
    [InlineData("func Clone() -> Item => Item(Number)")]
    public void NeoClr_WithHostReferences_BindsCopyWithoutMemberMethod(string convention)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Item(var Number: int) {
                {{convention}}
            }
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = CreateNeoClrCompilation(tree);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClr_WithHostReferences_BindsOrdinaryStructValueCopy()
    {
        var tree = SyntaxTree.ParseText("""
            struct Item(var Number: int)
            func Change(item: Item) -> Item => item with { Number = 2 }
            """);
        var compilation = CreateNeoClrCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var expression = tree.GetRoot().DescendantNodes().OfType<WithExpressionSyntax>().Single();
        Assert.Equal("Item", model.GetTypeInfo(expression).Type?.Name);
    }

    private static Compilation CreateNeoClrCompilation(SyntaxTree tree)
    {
        var references = TestMetadataReferences.Default;
        var corePath = references.OfType<PortableExecutableReference>()
            .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
        using var core = Mono.Cecil.AssemblyDefinition.ReadAssembly(corePath);
        core.Name.Name = "NeoCLR.CoreProbe";
        core.Name.PublicKey = [];
        using var image = new MemoryStream();
        core.Write(image);
        var options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
            .WithRuntimeTypeOfContract(null);
        return Compilation.Create("NativeWith", [tree], [.. references, MetadataReference.CreateFromImage(image.ToArray())], options);
    }
}
