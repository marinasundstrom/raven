using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncProtectedExitsTests
{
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
