using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class LowererPipelineTests
{
    internal interface Host : SourceContainerServices, LoweringContext { }

    private static MethodSymbol Owner(TypeSymbol result, bool exceptionHandling)
    {
        var services = Make<Host>(SymbolKind.Assembly, "Services");
        Set(services, "get_LoweringTrace", null);
        Set(services, "get_IsReleaseOptimizationEnabled", false);
        Set(services, "get_Operators", new PortableLoopLoweringContractTests.Services());
        Set(services, "get_UnitTypeSymbol", Named("Core", "Unit"));
        Set(services, "get_DisposalContract", new RuntimeDisposalContract("Core", "IDisposable", exceptionHandling));
        Set(services, "get_HasPropagationContract", false);
        var assembly = new SourceAssemblySymbol(services, "Host", []);
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Owner");
        Set(owner, "get_ContainingAssembly", assembly);
        Set(owner, "get_ReturnType", result);
        Set(owner, "get_IsAsync", false);
        return owner;
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyMethodBodyPromotesTrailingValue(bool exceptionHandling)
    {
        var type = Named("App", "Value");
        var owner = Owner(type, exceptionHandling);
        var value = new BoundDefaultValueExpression(type);
        var body = new BoundBlockStatement([new BoundExpressionStatement(value)], [], false);

        var method = Lowerer.LowerBlock(owner, body);
        var nested = Assert.IsType<BoundBlockStatement>(Lowerer.LowerStatement(owner, body));

        Assert.False(method.IntroduceILScope);
        Assert.False(nested.IntroduceILScope);
        Assert.Same(value, Assert.IsType<BoundReturnStatement>(Assert.Single(method.Statements)).Expression);
        Assert.Same(value, Assert.IsType<BoundExpressionStatement>(Assert.Single(nested.Statements)).Expression);
        Assert.IsType<BoundExpressionStatement>(Assert.Single(body.Statements));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LambdaBodyUsesItsOwnReturnTypeAndScope(bool exceptionHandling)
    {
        var type = Named("App", "Value");
        var owner = Owner(type, exceptionHandling);
        var value = new BoundDefaultValueExpression(type);
        var body = new BoundBlockExpression([new BoundExpressionStatement(value)], type, [], false);
        var lambda = new BoundFunctionExpression([], type, body, owner, Named("App", "Callback"), [], []);

        var outerResult = Named("Core", "Void");
        Set(outerResult, "get_SpecialType", SpecialType.System_Void);
        var outer = Owner(outerResult, exceptionHandling);
        var lowered = Assert.IsType<BoundFunctionExpression>(Lowerer.LowerExpression(outer, lambda));
        Assert.Same(owner, lowered.Symbol);
        var result = Assert.IsType<BoundBlockExpression>(lowered.Body);
        Assert.False(result.IntroduceILScope);
        Assert.Same(value, Assert.IsType<BoundReturnStatement>(Assert.Single(result.Statements)).Expression);
    }
}
