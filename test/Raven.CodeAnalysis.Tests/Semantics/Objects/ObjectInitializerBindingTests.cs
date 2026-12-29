using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class ObjectInitializerBindingTests : CompilationTestBase
{
    [Theory]
    [InlineData("", "Root", false)]
    [InlineData("", "Root", true)]
    [InlineData("var Value: int { get; set; }", "Middle", false)]
    [InlineData("var Value: int { get; set; }", "Middle", true)]
    public void InitializerSelectsNearestDeclarationAcrossBaseTypes(string declaration, string owner, bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation($$"""
            open class Root { var Value: int { get; set; } }
            open class Middle : Root { {{declaration}} }
            class Leaf : Middle {}
            let item = Leaf { Value = 1 }
            """);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var name = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ObjectInitializerAssignmentEntrySyntax>()).Name;
        var member = compilation.GetSemanticModel(tree).GetSymbolInfo(name).Symbol;
        Assert.Equal(owner, member?.ContainingType?.Name);
        if (!diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void InitializerValueCannotAssignAnUnrelatedInitOnlyProperty()
    {
        var (compilation, _) = CreateCompilation("""
            class Item {
                val Value: int { get; init; }
            }
            func Consume(value: unit) -> int => 1
            let other = Item { Value = 0 }
            let item = Item { Value = Consume(other.Value = 2) }
            """);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0200");
    }

    [Theory]
    [InlineData("var Value: int { get; private set; }", "Value = 1", "RAV0200")]
    [InlineData("var Value: int { get; private set; }", "Value += 1", "RAV0200")]
    [InlineData("var Value: int { private get; set; }", "Value += 1", "RAV0500")]
    [InlineData("var Content: int { get; private set; }", "1", "RAV0200")]
    [InlineData("private event Changed: System.Action", "Changed += () => ()", "RAV0500")]
    [InlineData("private event Changed: System.Action", "Changed -= () => ()", "RAV0500")]
    [InlineData("static var Value: int = 0", "Value = 1", "RAV0117")]
    public void InitializerRequiresWritableInstanceMember(string declaration, string entry, string expected)
    {
        var (compilation, _) = CreateCompilation($$"""
            class Item {
                {{declaration}}
            }
            let item = Item { {{entry}} }
            """);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expected, error.Id);
    }

    [Theory]
    [InlineData("val Value: int { init; }", "Value = 1")]
    [InlineData("val Value: int { init; }", "Value += 1")]
    [InlineData("var Value: int { get; private set; }", "Value += 1")]
    [InlineData("private event Changed: System.Action", "Changed += () => ()")]
    public void OwnerCanInitializeAccessibleMembersAndQueryTheirSymbols(string declaration, string entry)
    {
        var (compilation, tree) = CreateCompilation($$"""
            class Item {
                {{declaration}}
                static func Make() -> Item => Item { {{entry}} }
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var name = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ObjectInitializerAssignmentEntrySyntax>()).Name;
        var member = compilation.GetSemanticModel(tree).GetSymbolInfo(name).Symbol;
        Assert.NotNull(member);
        Assert.Equal(name.Identifier.ValueText, member.Name);
        Assert.Equal("Item", member.ContainingType!.Name);
    }
}
