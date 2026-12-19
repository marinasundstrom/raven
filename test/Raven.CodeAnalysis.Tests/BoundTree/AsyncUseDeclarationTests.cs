using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncUseDeclarationTests
{
    [Fact]
    public void NestedCallablesChooseTheirOwnDisposalMode()
    {
        var services = new UseDisposalContractTests.Services();
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var nested = new BoundBlockExpression([Declaration(services.Unit)], services.Unit);
        var lambda = new BoundFunctionExpression([], services.Unit, nested, method, services.Unit, [], []);
        var lowerer = new AsyncUseDeclarationLowerer(services);
        Assert.Same(lambda, lowerer.VisitExpression(lambda));
        var function = new BoundFunctionStatement(method);
        Assert.Same(function, lowerer.VisitStatement(function));
        Assert.Empty(services.Lookups);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyTheLoweredResourceLeavesTheEnclosingCleanupList(bool expression)
    {
        var services = new UseDisposalContractTests.Services();
        var (type, _) = UseDisposalContractTests.Protocol("IDisposable");
        services.Types[("System.IDisposable", null)] = type;
        Set(type, "get_IsReferenceType", false);
        Set(type, "get_IsValueType", true);
        var declaration = Declaration(type);
        var local = declaration.Declarators.Single().Local;
        var other = Make<LocalSymbol>(SymbolKind.Local, "outer");
        var lowerer = new AsyncUseDeclarationLowerer(services);
        if (expression)
        {
            var block = new BoundBlockExpression([declaration], services.Unit, [local, other], introduceILScope: false);
            var result = Assert.IsType<BoundBlockExpression>(lowerer.VisitExpression(block));
            Assert.False(result.IntroduceILScope);
            Assert.Same(other, Assert.Single(result.LocalsToDispose));
        }
        else
        {
            var block = new BoundBlockStatement([declaration], [local, other], introduceILScope: false);
            var result = lowerer.Rewrite(block);
            Assert.False(result.IntroduceILScope);
            Assert.Same(other, Assert.Single(result.LocalsToDispose));
        }
        Assert.NotEmpty(services.Lookups);
    }

    private static BoundLocalDeclarationStatement Declaration(TypeSymbol type)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        Set(local, "get_Type", type);
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        return new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)], isUsing: true);
    }
}
