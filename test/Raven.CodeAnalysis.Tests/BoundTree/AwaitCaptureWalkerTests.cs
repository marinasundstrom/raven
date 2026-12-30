using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AwaitCaptureWalkerTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Value");

    private static LabelSymbol Label(string name)
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, name);
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return label;
    }

    private static BoundLabeledStatement Mark(LabelSymbol label) => new(label, new BoundBlockStatement([]));

    [Fact]
    public void CaptureIndexesJumpsAcrossNestedAndSiblingResourceScopes()
    {
        var outer = Local();
        var inner = Local();
        var sibling = Local();
        var outside = Label("outside");
        var parent = Label("parent");
        var same = Label("same");
        var other = Label("other");
        var scopes = new AsyncDisposalScopes();
        var body = new BoundBlockStatement([
            new BoundBlockStatement([
                Declare(outer),
                new BoundBlockStatement([Declare(inner), Mark(same), Suspend()], [inner]),
                new BoundBlockStatement([Mark(other)], [sibling]),
                Mark(parent)
            ], [outer]),
            Mark(outside)
        ]);

        var captures = AwaitCaptureWalker.Analyze(body, out var order, scopes);
        Assert.True(captures[outer]);
        Assert.True(captures[inner]);
        Assert.Equal(2, order.Length);
        Assert.Equal(0, scopes.Count);
        scopes.Enter([outer]);
        scopes.Enter([inner]);
        Assert.Same(inner, scopes.GetLocal(1));
        Assert.Equal(2, scopes.RetainedDepth(same));
        Assert.Equal(1, scopes.RetainedDepth(parent));
        Assert.Equal(1, scopes.RetainedDepth(other));
        Assert.Equal(0, scopes.RetainedDepth(outside));
        Assert.Equal(2, scopes.RetainedDepth(Label("generated")));
        scopes.Exit([inner]);
        Assert.Same(outer, scopes.GetLocal(0));
        Assert.Equal(1, scopes.RetainedDepth(parent));
    }

    [Fact]
    public void HandlerResourcesAreRetainedOnlyWithinTheHandler()
    {
        var resource = Local();
        var inside = Label("inside");
        var after = Label("after");
        var handler = new BoundCatchClause(_type, null, null, null, new BoundBlockStatement([Mark(inside)], [resource]));
        var body = new BoundBlockStatement([new BoundTryStatement(new BoundBlockStatement([]), [handler], null), Mark(after)]);
        var scopes = new AsyncDisposalScopes();
        AwaitCaptureWalker.Analyze(body, out _, scopes);
        scopes.Enter([resource]);
        Assert.Equal(1, scopes.RetainedDepth(inside));
        Assert.Equal(0, scopes.RetainedDepth(after));
    }

    [Fact]
    public void CaptureUsesIdentityAndDeclarationOrderAndPreservesDisposal()
    {
        var first = Local();
        var second = Local();
        var third = Local();
        var body = new BoundBlockStatement([
            Declare(first),
            new BoundBlockStatement([Declare(second, true), Suspend()]),
            Declare(third),
            Suspend()
        ], [third]);

        var captures = AwaitCaptureWalker.Analyze(body, out var order);
        Assert.Equal(3, captures.Count);
        Assert.Collection(order, x => Assert.Same(first, x), x => Assert.Same(second, x), x => Assert.Same(third, x));
        Assert.False(captures[first]);
        Assert.True(captures[second]);
        Assert.True(captures[third]);
    }

    [Fact]
    public void InitializerSuspendsBeforeItsLocalIsDeclared()
    {
        var first = Local();
        var second = Local();
        var declaration = new BoundLocalDeclarationStatement([
            new BoundVariableDeclarator(first, null),
            new BoundVariableDeclarator(second, Await())
        ]);
        var captures = AwaitCaptureWalker.Analyze(new BoundBlockExpression([declaration], _type), out var order);
        Assert.Same(first, Assert.Single(order));
        Assert.False(captures.ContainsKey(second));
    }

    [Fact]
    public void ClosedBlocksAndNestedLambdasDoNotLeakCaptures()
    {
        var lambda = new BoundFunctionExpression([], _type, Await(), Method("Nested"), _type, [], []);
        var body = new BoundBlockStatement([
            new BoundBlockStatement([Declare(Local())]),
            Suspend(),
            Declare(Local()),
            new BoundExpressionStatement(lambda)
        ]);
        Assert.Empty(AwaitCaptureWalker.Analyze(body));
    }

    [Fact]
    public void CatchLocalAndPatternAreScopedToTheHandler()
    {
        var exception = Local();
        var binding = Local();
        Set(binding, "get_Type", _type);
        Set(binding, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var pattern = new BoundDeclarationPattern(_type, new BoundSingleVariableDesignator(binding));
        var clause = new BoundCatchClause(_type, exception, pattern, null, new BoundBlockStatement([Suspend()]));
        var region = new BoundTryStatement(new BoundBlockStatement([]), [clause], null);
        var captures = AwaitCaptureWalker.Analyze(new BoundBlockStatement([region]));
        Assert.True(captures.ContainsKey(exception));
        Assert.True(captures.ContainsKey(binding));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PatternBindingIsVisibleOnlyInTheSuccessBranch(bool success)
    {
        var local = Local();
        Set(local, "get_Type", _type);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var pattern = new BoundDeclarationPattern(_type, new BoundSingleVariableDesignator(local));
        var test = new BoundIsPatternExpression(new BoundDefaultValueExpression(_type), pattern, _type);
        var empty = new BoundBlockStatement([]);
        var branch = new BoundIfStatement(test, success ? Suspend() : empty, success ? empty : Suspend());
        var captures = AwaitCaptureWalker.Analyze(new BoundBlockStatement([branch]));
        Assert.Equal(success, captures.ContainsKey(local));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ImplicitAdvanceSuspendsBeforeBindingTheLoopItem(bool asynchronous)
    {
        var outer = Local();
        var item = Local();
        var loop = new BoundForStatement(item, Iteration(asynchronous), new BoundDefaultValueExpression(_type), new BoundBlockStatement([]));
        var captures = AwaitCaptureWalker.Analyze(new BoundBlockStatement([Declare(outer), loop]));
        Assert.Equal(asynchronous, captures.ContainsKey(outer));
        Assert.False(captures.ContainsKey(item));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void YieldFromCapturesOnlyForAsyncIteration(bool expression, bool asynchronous)
    {
        var outer = Local();
        var value = new BoundDefaultValueExpression(_type);
        var kind = asynchronous ? IteratorMethodKind.AsyncEnumerable : IteratorMethodKind.Enumerable;
        var iteration = Iteration(asynchronous);
        BoundStatement statement = expression
            ? new BoundExpressionStatement(new BoundYieldExpression(value, _type, kind, _type, iteration))
            : new BoundYieldStatement(value, _type, kind, iteration);
        var captures = AwaitCaptureWalker.Analyze(new BoundBlockStatement([Declare(outer), statement]));
        Assert.Equal(asynchronous, captures.ContainsKey(outer));
    }

    private ForIterationInfo Iteration(bool asynchronous) => asynchronous
        ? ForIterationInfo.ForAsync(_type, Method("GetAsyncEnumerator"), Method("MoveNextAsync"), Method("get_Current"))
        : ForIterationInfo.ForNonGeneric(_type);

    private BoundExpressionStatement Suspend() => new(Await());

    private BoundAwaitExpression Await() =>
        new(new BoundDefaultValueExpression(_type), _type, _type, Method("GetAwaiter"), Method("GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));

    private static BoundLocalDeclarationStatement Declare(LocalSymbol local, bool use = false) =>
        new([new BoundVariableDeclarator(local, null)], use);

    private static MethodSymbol Method(string name) => Make<MethodSymbol>(SymbolKind.Method, name);

    private static LocalSymbol Local() => Make<LocalSymbol>(SymbolKind.Local, "value");
}
