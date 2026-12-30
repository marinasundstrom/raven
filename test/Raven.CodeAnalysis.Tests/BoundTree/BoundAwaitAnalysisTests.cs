using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundAwaitAnalysisTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Value");

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void IterationKindDeterminesImplicitSuspension(bool asynchronous)
    {
        var value = new BoundDefaultValueExpression(_type);
        var iteration = asynchronous
            ? ForIterationInfo.ForAsync(_type, Method("GetAsyncEnumerator"), Method("MoveNextAsync"), Method("get_Current"))
            : ForIterationInfo.ForNonGeneric(_type);
        var kind = asynchronous ? IteratorMethodKind.AsyncEnumerable : IteratorMethodKind.Enumerable;
        var loop = new BoundForStatement(null, iteration, value, new BoundBlockStatement([]));
        var statement = new BoundYieldStatement(value, _type, kind, iteration);
        var expression = new BoundYieldExpression(value, _type, kind, _type, iteration);
        Assert.Equal(asynchronous, BoundAwaitAnalysis.ContainsAwait(statement));
        Assert.Equal(asynchronous, BoundAwaitAnalysis.ContainsAwait(expression));
        Assert.Equal(asynchronous, BoundAwaitAnalysis.ContainsAwait(loop));
        Assert.Equal(asynchronous, BoundAwaitAnalysis.ContainsAwait(new BoundBlockStatement([loop])));
    }

    [Fact]
    public void OrdinaryLoopVisitsBothCollectionAndBody()
    {
        var iteration = ForIterationInfo.ForNonGeneric(_type);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(new BoundForStatement(null, iteration, Await(), new BoundBlockStatement([]))));
        Assert.True(BoundAwaitAnalysis.ContainsAwait(new BoundForStatement(null, iteration, new BoundDefaultValueExpression(_type),
            new BoundExpressionStatement(Await()))));
    }

    [Fact]
    public void NestedFunctionsAreIndependentOfTheirEnclosingBody()
    {
        var method = Method("Nested");
        var awaited = Await();
        var lambda = new BoundFunctionExpression([], _type, awaited, method, _type, [], []);
        var block = new BoundBlockStatement([new BoundFunctionStatement(method), new BoundExpressionStatement(lambda)]);
        Assert.False(BoundAwaitAnalysis.ContainsAwait(block));
        Assert.True(BoundAwaitAnalysis.ContainsAwait(lambda.Body));
    }

    [Fact]
    public void DeclarationTraversalIncludesLaterInitializers()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        var declaration = new BoundLocalDeclarationStatement([
            new BoundVariableDeclarator(local, null),
            new BoundVariableDeclarator(local, Await())
        ]);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(declaration));
    }

    [Fact]
    public void ProtectedRegionsAndReturnsIncludeTheirAwaitedOperands()
    {
        var body = new BoundBlockStatement([new BoundReturnStatement(Await())]);
        var region = new BoundTryStatement(new BoundBlockStatement([]), [], body);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(region));
        Assert.Throws<ArgumentNullException>("node", () => BoundAwaitAnalysis.ContainsAwait(null!));
    }

    private BoundAwaitExpression Await() =>
        new(new BoundDefaultValueExpression(_type), _type, _type, Method("GetAwaiter"), Method("GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted"));

    private static MethodSymbol Method(string name) => Make<MethodSymbol>(SymbolKind.Method, name);
}
