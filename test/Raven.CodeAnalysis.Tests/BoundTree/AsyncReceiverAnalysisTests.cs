using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncReceiverAnalysisTests
{
    private readonly NamedTypeSymbol _owner = Named("Core", "Example.Owner");
    private readonly NamedTypeSymbol _frame = Named("Core", "Example.<>c__DisplayClass_1");

    [Fact]
    public void CapturedSelfIsDistinctFromTheClosureFrameAndOtherCaptures()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "other");
        Set(local, "get_Type", _owner);
        Assert.Null(AsyncReceiverAnalysis.CapturedSelf(Lambda(local, Field(_frame))));
        Assert.Same(_owner, AsyncReceiverAnalysis.CapturedSelf(Lambda(local, Field(_frame), _owner)));
        Assert.Null(AsyncReceiverAnalysis.CapturedSelf(Make<MethodSymbol>(SymbolKind.Method, "Run")));
    }

    [Fact]
    public void CapturedSelfIsFoundInsideNestedBlocks()
    {
        var lambda = Lambda(Make<LocalSymbol>(SymbolKind.Local, "value"));
        var body = new BoundBlockStatement([Body(new BoundSelfExpression(_owner))]);
        Assert.Same(_owner, AsyncReceiverAnalysis.Resolve(lambda, body, null));
    }

    [Fact]
    public void LoweredClosureFieldSuppliesTheReceiverWithoutSourceCaptures()
    {
        var body = Body(new BoundFieldAccess(Field(_frame)));
        Assert.Same(_frame, AsyncReceiverAnalysis.Resolve(Lambda(), body, null));
        Assert.Null(AsyncReceiverAnalysis.Resolve(Lambda(), Body(new BoundFieldAccess(Field(_owner))), null));
        var userType = Named("Core", "Example.MyDisplayClass");
        Assert.Null(AsyncReceiverAnalysis.Resolve(Lambda(), Body(new BoundFieldAccess(Field(userType))), null));
    }

    [Fact]
    public void NestedLambdaDoesNotSupplyAnOuterReceiver()
    {
        var node = new BoundFunctionExpression([], _owner, new BoundFieldAccess(Field(_frame)),
            Make<MethodSymbol>(SymbolKind.Method, "Nested"), _owner, [], []);
        Assert.Null(AsyncReceiverAnalysis.Resolve(Lambda(), Body(node), null));
    }

    [Fact]
    public void ExplicitReceiverPrecedesCapturedFieldWhichPrecedesOtherCaptures()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_ContainingType", _owner);
        var lambda = Lambda(local, Field(_frame));
        var body = Body(new BoundSelfExpression(_owner));
        Assert.Same(_owner, AsyncReceiverAnalysis.Resolve(lambda, body, _owner));
        Assert.Same(_frame, AsyncReceiverAnalysis.Resolve(lambda, body, null));
        Assert.Same(_owner, AsyncReceiverAnalysis.Resolve(Lambda(local), Body(new BoundSelfExpression(_frame)), null));
    }

    private SourceLambdaSymbol Lambda(params Symbol[] captures)
    {
        var lambda = new SourceLambdaSymbol([], _owner, _owner, isAsync: true);
        lambda.SetCapturedVariables(captures);
        return lambda;
    }

    private FieldSymbol Field(NamedTypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "value");
        Set(field, "get_ContainingType", type);
        Set(field, "get_Type", _owner);
        return field;
    }

    private static BoundBlockStatement Body(BoundExpression expression) => new([new BoundExpressionStatement(expression)]);
}
