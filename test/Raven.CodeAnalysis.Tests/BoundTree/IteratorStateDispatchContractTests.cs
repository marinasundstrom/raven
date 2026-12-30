using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorStateDispatchContractTests
{
    private readonly BoundBinaryRepresentationTests.Services _services = new();
    private readonly MethodSymbol _method = Make<MethodSymbol>(SymbolKind.Method, "MoveNext");

    private IteratorStateDispatch CreateDispatch()
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "state");
        Set(field, "get_Type", _services.GetSpecialType(SpecialType.System_Int32));
        return new IteratorStateDispatch(_services, _method, field);
    }

    [Fact]
    public void StateNumbersAndComparisonOperatorsBelongToOneMachine()
    {
        var dispatch = CreateDispatch();
        var start = dispatch.Allocate();
        var resume = dispatch.Allocate();
        Assert.Equal(0, start.Value);
        Assert.Equal(1, resume.Value);
        Assert.NotSame(start.Label, resume.Label);
        Assert.Same(_method, resume.Label.ContainingSymbol);
        var equality = dispatch.IsState(start.Value);
        var cleanup = new BoundBlockStatement([]);
        dispatch.GuardFinally(cleanup);
        var lookups = _services.Lookups;
        Assert.Same(equality.Operator, dispatch.IsState(resume.Value).Operator);
        dispatch.GuardFinally(cleanup);
        Assert.Equal(lookups, _services.Lookups);
        Assert.Equal(0, CreateDispatch().Count);
    }

    [Fact]
    public void NestedRegionsRouteResumptionThroughEachEnclosingEntry()
    {
        var dispatch = CreateDispatch();
        var start = dispatch.Allocate();
        var outer = dispatch.Allocate();
        var inner = dispatch.Allocate();
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var cleanup = new BoundBlockStatement([]);
        var region = new BoundTryStatement(new BoundBlockStatement([], [local], introduceILScope: false),
            [], cleanup, BoundTryStatementKind.UsingLifetime);
        Assert.Same(region, dispatch.Protect(region, dispatch.Count));

        var nested = Assert.IsType<BoundBlockStatement>(dispatch.Protect(region, inner.Value));
        var nestedEntry = Assert.Single(nested.Statements.OfType<BoundLabeledStatement>()).Label;
        var rewritten = Assert.Single(nested.Statements.OfType<BoundTryStatement>());
        Assert.False(rewritten.TryBlock.IntroduceILScope);
        Assert.Same(local, Assert.Single(rewritten.TryBlock.LocalsToDispose));
        Assert.Same(cleanup, rewritten.FinallyBlock);
        Assert.Equal(region.Kind, rewritten.Kind);
        Assert.Empty(rewritten.CatchClauses);
        Assert.Same(inner.Label, Target(rewritten.TryBlock.Statements, inner.Value));

        var enclosing = Assert.IsType<BoundBlockStatement>(dispatch.Protect(new BoundTryStatement(nested, [], cleanup), outer.Value));
        var entry = Assert.Single(enclosing.Statements.OfType<BoundLabeledStatement>()).Label;
        var body = Assert.Single(enclosing.Statements.OfType<BoundTryStatement>()).TryBlock;
        Assert.Same(outer.Label, Target(body.Statements, outer.Value));
        Assert.Same(nestedEntry, Target(body.Statements, inner.Value));

        var after = dispatch.Allocate();
        var targets = new List<BoundStatement>();
        dispatch.AppendTo(targets);
        Assert.Same(start.Label, Target(targets, start.Value));
        Assert.Same(entry, Target(targets, outer.Value));
        Assert.Same(entry, Target(targets, inner.Value));
        Assert.Same(after.Label, Target(targets, after.Value));
    }

    private static LabelSymbol Target(IEnumerable<BoundStatement> statements, int state) =>
        statements.OfType<BoundConditionalGotoStatement>().Single(branch =>
            branch.Condition is BoundBinaryExpression { Right: BoundLiteralExpression { Value: int value } } &&
            value == state).Target;
}
