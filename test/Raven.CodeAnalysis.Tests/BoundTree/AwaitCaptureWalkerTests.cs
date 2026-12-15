using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AwaitCaptureWalkerTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Value");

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
        Set(binding, "get_DeclaringSyntaxReferences", System.Collections.Immutable.ImmutableArray<SyntaxReference>.Empty);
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
        Set(local, "get_DeclaringSyntaxReferences", System.Collections.Immutable.ImmutableArray<SyntaxReference>.Empty);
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
