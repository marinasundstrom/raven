using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class LowererLoopVisitorTests
{
    private readonly MethodSymbol _owner = Make<MethodSymbol>(SymbolKind.Method, "Owner");
    private readonly LowererTestContext _context = new();

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TransferUsesCurrentLoopThenRestoresOuterScope(bool isContinue)
    {
        var visitor = new Lowerer(_owner, _context, null);
        PortableLoopLoweringServices loops = visitor;
        var end = loops.Label("end");
        var next = loops.Label("next");
        BoundStatement transfer = isContinue ? new BoundContinueStatement() : new BoundBreakStatement();
        var branch = Assert.IsType<BoundGotoStatement>(loops.Body(transfer, end, next));
        Assert.Same(isContinue ? next : end, branch.Target);
        Assert.Same(_owner, branch.Target.ContainingSymbol);
        Assert.Equal(isContinue, branch.IsBackward);
        Assert.Same(transfer, visitor.VisitStatement(transfer));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RetainedForOwnsUnlabelledExpressionTransfers(bool isContinue)
    {
        var visitor = new Lowerer(_owner, _context, null);
        PortableLoopLoweringServices loops = visitor;
        var type = _context.UnitTypeSymbol;
        BoundExpression transfer = isContinue ? new BoundContinueExpression(null, type) : new BoundBreakExpression(null, type);
        var retained = new BoundForStatement(null, ForIterationInfo.ForNonGeneric(type), new BoundUnitExpression(type),
            new BoundExpressionStatement(transfer));

        var result = Assert.IsType<BoundForStatement>(loops.Body(retained, loops.Label("end"), loops.Label("next")));
        var expression = Assert.IsType<BoundExpressionStatement>(result.Body).Expression;
        var branch = Assert.Single(Assert.IsType<BoundBlockExpression>(expression).Statements);
        Assert.IsType(isContinue ? typeof(BoundContinueStatement) : typeof(BoundBreakStatement), branch);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RangePlanningRespectsCapabilitiesAndNestedFunctionBoundary(bool ranges)
    {
        var type = _context.GetSpecialType(SpecialType.System_Int32);
        BoundExpression Literal(int n) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, n, type);
        var start = Literal(0);
        var iteration = ForIterationInfo.ForRange(type, start, Literal(3), Literal(1), rangeUpperExclusive: true);
        var loop = new BoundForStatement(null, iteration, start, new BoundContinueStatement());
        var lambda = new BoundFunctionExpression([], type, new BoundBlockExpression([loop], type),
            Make<MethodSymbol>(SymbolKind.Method, "Nested"), type, [], []);
        var body = new BoundBlockStatement([loop, new BoundExpressionStatement(lambda)]);

        var result = Lowerer.LowerPortableLoops(_owner, _context, body, arrays: !ranges, ranges: ranges);
        var statements = result.Statements.ToArray();
        Assert.Equal(!ranges, statements[0] is BoundForStatement);
        Assert.Same(lambda, Assert.IsType<BoundExpressionStatement>(statements[1]).Expression);
    }
}
