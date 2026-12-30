using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class InitializerLambdaNameContractTests
{
    [Fact]
    public void TypeInitializerLambdasHaveDistinctStableOrdinals()
    {
        var tree = SyntaxTree.ParseText("class C { val First: () -> int = () => 1\nval Other: () -> int = () => 2 }");
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var lambdas = declaration.DescendantNodes().OfType<FunctionExpressionSyntax>().ToArray();
        var owner = Owner(declaration.GetReference());
        Assert.Equal("<lambda>b__0", Lambda(owner, lambdas[0]).Name);
        Assert.Equal("<lambda>b__1", Lambda(owner, lambdas[1]).Name);
        Assert.Equal(Lambda(owner, lambdas[1]).Name, Lambda(owner, lambdas[1]).Name);
    }

    [Fact]
    public void PartialDeclarationsWithEqualOffsetsHaveDifferentOrdinals()
    {
        const string source = "partial class C { val First: () -> int = () => 1 }";
        var firstTree = SyntaxTree.ParseText(source, path: "first.rvn");
        var secondTree = SyntaxTree.ParseText(source.Replace("First", "Other"), path: "second.rvn");
        var firstDeclaration = firstTree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var secondDeclaration = secondTree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var first = firstDeclaration.DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var second = secondDeclaration.DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        Assert.Equal(first.Span.Start, second.Span.Start);
        var owner = Owner(firstDeclaration.GetReference(), secondDeclaration.GetReference());
        Assert.Equal("<lambda>b__0", Lambda(owner, first).Name);
        Assert.Equal("<lambda>b__1", Lambda(owner, second).Name);
    }

    private static NamedTypeSymbol Owner(params SyntaxReference[] declarations)
    {
        var owner = Make<NamedTypeSymbol>(SymbolKind.Type, "C", TypeKind.Class);
        Set(owner, "get_DeclaringSyntaxReferences", declarations.ToImmutableArray());
        return owner;
    }

    private static SourceLambdaSymbol Lambda(Symbol owner, FunctionExpressionSyntax expression)
        => new([], Named("Test", "Result"), owner, locations: [expression.GetLocation()]);
}
