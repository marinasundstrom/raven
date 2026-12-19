using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncProtectedExitsTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConditionalTransfersDistinguishExternalAndForwardInternalTargets(bool jumpIfTrue)
    {
        var inside = Label("inside");
        var outside = Label("outside");
        var condition = new BoundDefaultValueExpression(Named("Core", "Boolean"));
        var block = new BoundBlockStatement([
            new BoundConditionalGotoStatement(inside, condition, jumpIfTrue),
            new BoundConditionalGotoStatement(outside, condition, jumpIfTrue),
            new BoundLabeledStatement(inside, new BoundBlockStatement([]))
        ]);

        Assert.Same(outside, Assert.Single(AsyncProtectedExits.Collect(block).ExternalGotoTargets));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void OnlyTakenConditionalTransfersLeaveThroughFinally(bool condition, bool jumpIfTrue)
    {
        var literal = new BoundLiteralExpression(condition ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral,
            condition, Named("Core", "Boolean"));
        var body = new BoundBlockStatement([new BoundConditionalGotoStatement(Label("outside"), literal, jumpIfTrue)]);
        var cleanup = Label("finally");
        var rewritten = AsyncProtectedExitRewriter.Rewrite(body, AsyncProtectedExits.Collect(body),
            Local("exitKind"), null, cleanup, Named("Core", "Unit"));
        var reachable = AsyncProtectedExits.Collect(ControlFlowOptimizer.Rewrite(rewritten));
        if (condition == jumpIfTrue)
            Assert.Same(cleanup, Assert.Single(reachable.ExternalGotoTargets));
        else
            Assert.Empty(reachable.ExternalGotoTargets);
    }

    [Fact]
    public void ReturningAnAwaitedValuePreservesSuspensionBeforeCleanup()
    {
        var type = Named("Core", "Result");
        var awaited = new BoundAwaitExpression(new BoundDefaultValueExpression(type), type, type,
            Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"), Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));
        var body = new BoundBlockStatement([new BoundReturnStatement(awaited)]);
        var cleanup = Label("finally");
        var rewritten = AsyncProtectedExitRewriter.Rewrite(body, AsyncProtectedExits.Collect(body),
            Local("exitKind"), Local("result"), cleanup, Named("Core", "Unit"));
        Assert.True(BoundAwaitAnalysis.ContainsAwait(rewritten));
        var exits = AsyncProtectedExits.Collect(rewritten);
        Assert.False(exits.HasReturn);
        Assert.Same(cleanup, Assert.Single(exits.ExternalGotoTargets));
    }

    private static LocalSymbol Local(string name)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", Named("Core", "Int32"));
        return local;
    }

    [Fact]
    public void ForwardAndBackwardJumpsStayLocalAndExternalTargetsKeepFirstUseOrder()
    {
        var inside = Label("inside");
        var first = Label("first");
        var last = Label("last");
        var block = new BoundBlockStatement([
            new BoundGotoStatement(inside),
            new BoundGotoStatement(first),
            new BoundLabeledStatement(inside, new BoundGotoStatement(last)),
            new BoundGotoStatement(inside, isBackward: true),
            new BoundGotoStatement(first)
        ]);

        var exits = AsyncProtectedExits.Collect(block);
        Assert.False(exits.HasReturn);
        Assert.Null(exits.ReturnType);
        Assert.Equal<LabelSymbol>([first, last], exits.ExternalGotoTargets);
    }

    [Fact]
    public void ReturnsPreserveTheFirstPayloadTypeAndDistinguishBareReturn()
    {
        var bare = new BoundReturnStatement(null);
        var exits = AsyncProtectedExits.Collect(bare);
        Assert.True(exits.HasReturn);
        Assert.Null(exits.ReturnType);
        Assert.Empty(exits.ExternalGotoTargets);

        var first = Named("Core", "First");
        var block = new BoundBlockStatement([
            bare,
            new BoundReturnStatement(new BoundDefaultValueExpression(first)),
            new BoundReturnStatement(new BoundDefaultValueExpression(Named("Core", "Second")))
        ]);
        Assert.Same(first, AsyncProtectedExits.Collect(block).ReturnType);
    }

    [Fact]
    public void NestedFunctionsOwnTheirLabelsJumpsAndReturns()
    {
        var type = Named("Core", "Value");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var outside = Label("outside");
        var nested = new BoundBlockExpression([
            new BoundLabeledStatement(outside, new BoundGotoStatement(Label("nested"))),
            new BoundReturnStatement(new BoundDefaultValueExpression(type))
        ], type);
        var lambda = new BoundFunctionExpression([], type, nested, method, type, [], []);
        var block = new BoundBlockStatement([
            new BoundFunctionStatement(method),
            new BoundExpressionStatement(lambda),
            new BoundGotoStatement(outside)
        ]);

        var exits = AsyncProtectedExits.Collect(block);
        Assert.False(exits.HasReturn);
        Assert.Same(outside, Assert.Single(exits.ExternalGotoTargets));
    }

    private static LabelSymbol Label(string name)
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, name);
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return label;
    }
}
