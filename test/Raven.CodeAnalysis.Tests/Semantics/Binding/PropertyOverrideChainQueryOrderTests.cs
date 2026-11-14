using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class PropertyOverrideChainQueryOrderTests
{
    public static IEnumerable<object[]> QueryOrders()
    {
        foreach (var initializer in new[] { "false", "Leaf().IsStatic", "Factory.Make().IsStatic" })
            foreach (var reverseTrees in new[] { false, true })
                foreach (var leafFirst in new[] { false, true })
                    yield return [initializer, reverseTrees, leafFirst];
    }

    [Theory]
    [MemberData(nameof(QueryOrders))]
    public void FieldBackedOverrideChainRemainsVirtualAcrossQueryOrders(string initializer, bool reverseTrees, bool leafFirst)
    {
        var sources = new[]
        {
            """
            interface Symbol { val IsStatic: bool { get; } }
            interface MethodSymbol : Symbol { }
            interface Entry : MethodSymbol { }
            abstract class Root : Symbol { virtual val IsStatic: bool => false }
            abstract class Source : Root { }
            """,
            $$"""
            open partial class Method : Source, MethodSymbol {
                private field _isStatic: bool = {{initializer}}
                override val IsStatic: bool => _isStatic
            }
            class Factory { static func Make() -> Method => Leaf() }
            """,
            "partial class Leaf : Method, Entry { override val IsStatic: bool => true }"
        };
        var trees = sources.Select(source => SyntaxTree.ParseText(source)).ToArray();
        var compilation = Compilation.Create("PropertyOverrideChain", reverseTrees ? trees.Reverse().ToArray() : trees,
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var declaration = trees[2].GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        if (leafFirst)
            _ = compilation.GetSemanticModel(trees[2]).GetDeclaredSymbol(declaration);

        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var property = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(trees[2]).GetDeclaredSymbol(declaration));
        var getter = Assert.IsType<SourceMethodSymbol>(property.GetMethod);
        Assert.True(getter.IsVirtual);
        Assert.True(getter.IsOverride);
        Assert.Equal("Method", getter.OverriddenMethod?.ContainingType.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }
}
