using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class VisibleValueLookupTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LookupAndEnumerationRespectDeclarationPositionAndNestedScopes(bool enumerateFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                func Run(input: int) -> int {
                    let before = 1
                    let callback: (int) -> int = (nested: int) => nested
                    let result = before + input
                    let later = 2
                    return result
                }
            }
            """);
        var model = Compilation.Create("Lookup", [tree], TestMetadataReferences.Default).GetSemanticModel(tree);
        var reference = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(node => node.Identifier.ValueText == "before");

        for (var pass = 0; pass < 2; pass++)
        {
            if ((pass == 0) == enumerateFirst)
            {
                var names = model.GetVisibleValueSymbols(reference, allowBindingFallback: true)
                    .Select(static symbol => symbol.Name).ToArray();
                Assert.Single(names, name => name == "before");
                Assert.Contains("input", names);
                Assert.DoesNotContain("nested", names);
                Assert.DoesNotContain("later", names);
            }
            else
            {
                Assert.IsAssignableFrom<LocalSymbol>(model.TryLookupVisibleValueSymbol(reference, "before", true));
                Assert.IsAssignableFrom<ParameterSymbol>(model.TryLookupVisibleValueSymbol(reference, "input", true));
                Assert.Null(model.TryLookupVisibleValueSymbol(reference, "nested", true));
                Assert.Null(model.TryLookupVisibleValueSymbol(reference, "later", true));
            }
        }
    }

    [Theory]
    [InlineData("item => item")]
    [InlineData("(item: int) => item")]
    public void LambdaIdentifierResolvesItsParameter(string lambda)
    {
        var tree = SyntaxTree.ParseText($"let callback: (int) -> int = {lambda}");
        var model = Compilation.Create("LambdaLookup", [tree], TestMetadataReferences.Default).GetSemanticModel(tree);
        var reference = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Last(node => node.Identifier.ValueText == "item");
        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(model.TryLookupVisibleValueSymbol(reference));
        Assert.Equal("item", parameter.Name);
        Assert.Equal(SpecialType.System_Int32, parameter.Type.SpecialType);
    }
}
