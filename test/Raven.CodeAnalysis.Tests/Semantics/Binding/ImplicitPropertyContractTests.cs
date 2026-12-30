using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ImplicitPropertyContractTests
{
    [Fact, Trait("Target", "Shared")]
    public void RebindingShorthandInterfacePropertyPreservesAccessors()
    {
        var compilation = Create("interface Base { var Value: int }");
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var property = Assert.IsType<SourcePropertySymbol>(model.GetDeclaredSymbol(declaration));
        var getter = Assert.IsType<SourceMethodSymbol>(property.GetMethod);
        var setter = Assert.IsType<SourceMethodSymbol>(property.SetMethod);
        var parameter = Assert.Single(setter.Parameters);
        var owner = property.ContainingType!;
        var binder = new TypeMemberBinder(new CompilationUnitBinder(new GlobalBinder(compilation), model), owner);
        binder.BindPropertyDeclaration(declaration);
        Assert.Same(getter, property.GetMethod);
        Assert.Same(setter, property.SetMethod);
        Assert.Same(parameter, Assert.Single(setter.Parameters));
        Assert.Same(getter, Assert.Single(owner.GetMembers(getter.Name)));
        Assert.Same(setter, Assert.Single(owner.GetMembers(setter.Name)));
        Assert.True(getter.IsAbstract);
        Assert.True(setter.IsAbstract);
        Assert.Null(property.BackingField);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetImplicitAccessorsOverrideBothSlots() => CheckOverride(TargetPlatform.DotNet);

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrImplicitAccessorsOverrideBothSlots() => CheckOverride(TargetPlatform.NeoCLR);

    private static void CheckOverride(TargetPlatform target)
    {
        var compilation = Create("""
            open class Base { virtual var Value: int }
            class Derived : Base { override var Value: int }
            """, target);
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Last();
        var property = Assert.IsType<SourcePropertySymbol>(model.GetDeclaredSymbol(declaration));
        foreach (var method in new[] { property.GetMethod, property.SetMethod })
        {
            var accessor = Assert.IsType<SourceMethodSymbol>(method);
            Assert.True(accessor.IsOverride);
            Assert.Equal("Base", accessor.OverriddenMethod?.ContainingType.Name);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("open class Base { val Value: int }", "val", "RAV0307")]
    [InlineData("open class Base { virtual val Value: int }", "var", "RAV0307")]
    [InlineData("open class Root { virtual val Value: int }; open class Base : Root { final override val Value: int }", "val", "RAV0310")]
    public void ImplicitOverridesRequireMatchingVirtualAccessors(string parent, string keyword, string expected)
    {
        var compilation = Create(parent + "\nclass Derived : Base { override " + keyword + " Value: int }");
        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, d => d.Id == expected);
        Assert.DoesNotContain(diagnostics, d => d.Id == "RAV0331");
    }

    private static Compilation Create(string source, TargetPlatform target = TargetPlatform.DotNet)
        => Compilation.Create("PropertyContracts", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
}
