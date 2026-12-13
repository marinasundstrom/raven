using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class YieldFromLowererContractTests
{
    private sealed class Conversions : TypeInferenceServices
    {
        public List<(TypeSymbol Source, TypeSymbol Destination)> Requests { get; } = [];

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.True(includeUserDefined);
            Requests.Add((source, destination));
            return new Conversion(isNumeric: true);
        }
    }

    [Theory]
    [InlineData(IteratorMethodKind.Enumerable, false)]
    [InlineData(IteratorMethodKind.Enumerator, false)]
    [InlineData(IteratorMethodKind.AsyncEnumerable, false)]
    [InlineData(IteratorMethodKind.AsyncEnumerable, true)]
    [InlineData(IteratorMethodKind.AsyncEnumerator, true)]
    public void StatementPreservesIterationAndConvertsEachElement(IteratorMethodKind kind, bool asyncSource)
    {
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Values");
        var conversions = new Conversions();
        var source = Named("Core", "Int32");
        var target = Named("Core", "Int64");
        var collection = new BoundUnitExpression(Named("Core", "Items"));
        var token = new BoundUnitExpression(Named("Core", "CancellationToken"));
        var iteration = asyncSource
            ? ForIterationInfo.ForAsync(source, Method("GetAsyncEnumerator"), Method("MoveNextAsync"),
                Method("Current"), Method("DisposeAsync")) with
            { CancellationToken = token }
            : ForIterationInfo.ForNonGeneric(source);
        var statement = new BoundYieldStatement(collection, target, kind, iteration);
        var result = YieldFromLowerer.Rewrite(owner, conversions, new BoundBlockStatement([statement]));
        var loop = Assert.IsType<BoundForStatement>(Assert.Single(result.Statements));
        Assert.Same(iteration, loop.Iteration);
        Assert.Same(collection, loop.Collection);
        Assert.Same(owner, loop.Local!.ContainingSymbol);
        Assert.Same(source, loop.Local.Type);
        Assert.False(loop.Local.IsMutable);
        var yielded = Assert.IsType<BoundYieldStatement>(loop.Body);
        Assert.Equal(kind, yielded.IteratorKind);
        Assert.Null(yielded.Iteration);
        Assert.Same(target, yielded.ElementType);
        var converted = Assert.IsType<BoundConversionExpression>(yielded.Expression);
        Assert.Same(target, converted.Type);
        Assert.Same(loop.Local, Assert.IsType<BoundLocalAccess>(converted.Expression).Local);
        var request = Assert.Single(conversions.Requests);
        Assert.Same(source, request.Source);
        Assert.Same(target, request.Destination);

        static MethodSymbol Method(string name) => Make<MethodSymbol>(SymbolKind.Method, name);
    }

    [Fact]
    public void ExpressionsProduceUnitAndUseDistinctLocalsWithoutIdentityConversions()
    {
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Values");
        var conversions = new Conversions();
        var type = Named("Core", "Item");
        var unit = Named("Core", "Unit");
        var iteration = ForIterationInfo.ForNonGeneric(type);
        var collection = new BoundUnitExpression(Named("Core", "Items"));
        var expression = new BoundYieldExpression(collection, type, IteratorMethodKind.Enumerable, unit, iteration);
        var statement = new BoundExpressionStatement(expression);
        var resource = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var body = new BoundBlockStatement([statement, statement], [resource], introduceILScope: false);
        var result = YieldFromLowerer.Rewrite(owner, conversions, body);
        Assert.False(result.IntroduceILScope);
        Assert.Same(resource, Assert.Single(result.LocalsToDispose));
        Assert.All(body.Statements, item => Assert.Same(statement, item));
        var locals = result.Statements.Select(item =>
        {
            var block = Assert.IsType<BoundBlockExpression>(Assert.IsType<BoundExpressionStatement>(item).Expression);
            Assert.Same(unit, block.Type);
            var statements = block.Statements.ToArray();
            Assert.Equal(2, statements.Length);
            var loop = Assert.IsType<BoundForStatement>(statements[0]);
            var yielded = Assert.IsType<BoundYieldStatement>(loop.Body);
            Assert.Same(loop.Local, Assert.IsType<BoundLocalAccess>(yielded.Expression).Local);
            var tail = Assert.IsType<BoundExpressionStatement>(statements[1]);
            Assert.Same(unit, Assert.IsType<BoundUnitExpression>(tail.Expression).Type);
            return loop.Local!;
        }).ToArray();
        Assert.Equal(2, locals.Length);
        Assert.NotSame(locals[0], locals[1]);
        Assert.NotEqual(locals[0].Name, locals[1].Name);
        Assert.Empty(conversions.Requests);
    }

    [Fact]
    public void OrdinaryYieldsAndNestedFunctionsRemainUnchanged()
    {
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Values");
        var conversions = new Conversions();
        var type = Named("Core", "Item");
        var value = new BoundUnitExpression(type);
        var inner = new BoundYieldExpression(value, type, IteratorMethodKind.Enumerable, type, ForIterationInfo.ForNonGeneric(type));
        var function = new BoundFunctionExpression([], type, inner, owner, type, [], []);
        var body = new BoundBlockStatement([
            new BoundYieldStatement(value, type, IteratorMethodKind.Enumerable),
            new BoundExpressionStatement(new BoundYieldExpression(value, type, IteratorMethodKind.Enumerable, type)),
            new BoundExpressionStatement(function)
        ]);
        Assert.Same(body, YieldFromLowerer.Rewrite(owner, conversions, body));
        Assert.Empty(conversions.Requests);
    }
}
