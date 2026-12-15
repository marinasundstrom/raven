using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class StructUnionDefaultStateFlowTests
{
    private readonly UnionSymbol _type = Make<UnionSymbol>(SymbolKind.Type, "Result", TypeKind.Struct);
    private readonly LocalSymbol _local;

    public StructUnionDefaultStateFlowTests()
    {
        Set(_type, "get_IsUnion", true);
        Set(_type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(_type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(_type, "get_Arity", 0);
        _local = new SourceLocalSymbol("result", _type, true, Make<Symbol>(SymbolKind.Method, "Read"), null, null, [], []);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void LoopUsesTheStateAtBreak(bool initial, bool assigned)
    {
        var body = Block(Assign(assigned), new BoundBreakStatement(), Assign(!assigned));
        Assert.Equal(assigned, Analyze(initial, new BoundLoopStatement(body)));
    }

    [Fact]
    public void ContinueCarriesDefaultToALaterBreak()
    {
        var body = Block(new BoundIfStatement(Active(), new BoundBreakStatement()), Assign(true), new BoundContinueStatement());
        Assert.True(Analyze(false, new BoundLoopStatement(body)));
    }

    [Fact]
    public void ReturningBranchDoesNotReachTheLaterBreak()
    {
        var exit = Block(Assign(true), new BoundReturnStatement(Active()));
        var body = Block(new BoundIfStatement(Active(), exit), new BoundBreakStatement());
        Assert.False(Analyze(false, new BoundLoopStatement(body)));
    }

    [Fact]
    public void WhileCanSkipTheBody()
    {
        Assert.True(Analyze(true, new BoundWhileStatement(Active(), Block(Assign(false), new BoundBreakStatement()))));
    }

    [Fact]
    public void NestedLoopCanExitItsParent()
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, "outer");
        var nested = new BoundLoopStatement(Block(Assign(true), new BoundBreakStatement(label)));
        var outer = new BoundLoopStatement(Block(nested, Assign(false), new BoundBreakStatement()));
        Assert.True(Analyze(false, new BoundLabeledStatement(label, outer)));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FinallyRunsBeforeTheBreakLeavesTheLoop(bool inactive)
    {
        var body = new BoundTryStatement(Block(Assign(!inactive), new BoundBreakStatement()), [], Block(Assign(inactive)));
        Assert.Equal(inactive, Analyze(!inactive, new BoundLoopStatement(body)));
    }

    [Fact]
    public void CatchAndNormalCompletionJoinBeforeFinally()
    {
        var handler = new BoundCatchClause(_type, null, null, null, Block(Assign(true)));
        var attempt = Block(Assign(false));
        Assert.True(Analyze(false, new BoundTryStatement(attempt, [handler], null)));
        Assert.False(Analyze(false, new BoundTryStatement(attempt, [handler], Block(Assign(false)))));
    }

    [Fact]
    public void BlockResultUsesTheFinalExpressionAndKeepsLocalChangesScoped()
    {
        var read = new BoundLocalAccess(_local);
        var block = new BoundBlockExpression([Assign(true), new BoundExpressionStatement(read)], _type);
        Assert.True(Analyze(false, Block(), block));
        Assert.False(Analyze(false, new BoundExpressionStatement(block), read));
    }

    private BoundExpression Active() => new BoundTypeExpression(_type);

    private BoundExpression Value(bool inactive) => inactive ? new BoundDefaultValueExpression(_type) : Active();

    private BoundStatement Assign(bool inactive) => new BoundAssignmentStatement(
        new BoundLocalAssignmentExpression(_local, new BoundLocalAccess(_local), Value(inactive), _type));

    private static BoundBlockStatement Block(params BoundStatement[] statements) => new(statements);

    private bool Analyze(bool initial, BoundStatement prior, BoundExpression? expression = null)
    {
        var syntax = SyntaxTree.ParseText("func Read() { Before()\n return result }").GetRoot()
            .DescendantNodes().OfType<ReturnStatementSyntax>().Single();
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(_local, Value(initial))]);
        var before = Block(declaration, prior);
        return StructUnionDefaultStateFlow.ExpressionMayBeDefault(expression ?? new BoundLocalAccess(_local), syntax,
            node => node is ExpressionStatementSyntax ? before : null);
    }
}
