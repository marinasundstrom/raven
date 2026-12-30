using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncStatementRewriterTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void AwaitedReturnUsesTheDeclaredCompletionContract(bool deferred, bool hasResult)
    {
        var (machine, builder, awaitValue) = AsyncSuspensionLoweringTests.Create(false, true, false);
        var number = machine.Services.GetSpecialType(SpecialType.System_Int32);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        var method = new SourceMethodSymbol("SetResult", unit, [], machine, machine, null, [], []);
        if (hasResult)
            method.SetParameters([new SourceParameterSymbol("value", number, method, machine, null, [], [])]);
        var members = new SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers(
            builder.BuilderField, null, null, null, method, null, builder.AwaitOnCompleted, null);
        var visitor = CreateVisitor(machine, members, deferred);
        var awaited = awaitValue(hasResult ? number : unit);
        var body = new BoundBlockStatement([new BoundReturnStatement(awaited)], introduceILScope: false);
        var rewritten = visitor.Rewrite(body);

        Assert.False(rewritten.IntroduceILScope);
        Assert.False(BoundAwaitAnalysis.ContainsAwait(rewritten));
        Assert.Single(visitor.GetDispatches());
        Assert.Equal(deferred, visitor.CompletionLabel is not null);
        Assert.Equal(deferred && hasResult, visitor.CompletionResult is not null);
        if (visitor.CompletionResult is { } result)
        {
            Assert.Same(number, result.Type);
            Assert.Same(machine.MoveNextMethod, result.ContainingSymbol);
        }
        Assert.Equal(0, visitor.Storage.Scopes.Count);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReturningABlockPreservesItsDisposalScope(bool expressionPosition)
    {
        var (machine, builder, _) = AsyncSuspensionLoweringTests.Create(false, false, false);
        var visitor = CreateVisitor(machine, builder, true);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        var resource = new SourceLocalSymbol("resource", unit, false, machine.MoveNextMethod, machine, null, [], []);
        var block = new BoundBlockExpression([new BoundExpressionStatement(new BoundUnitExpression(unit))],
            unit, [resource], introduceILScope: false);

        if (expressionPosition)
        {
            var result = Assert.IsType<BoundBlockExpression>(visitor.VisitExpression(new BoundReturnExpression(block, unit)));
            Assert.False(result.IntroduceILScope);
            Assert.Same(resource, Assert.Single(result.LocalsToDispose));
        }
        else
        {
            var result = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(new BoundReturnStatement(block)));
            Assert.False(result.IntroduceILScope);
            Assert.Same(resource, Assert.Single(result.LocalsToDispose));
        }
        var effect = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(new BoundExpressionStatement(block)));
        Assert.False(effect.IntroduceILScope);
        Assert.Same(resource, Assert.Single(effect.LocalsToDispose));
    }

    [Fact]
    public void BranchWithinScopeRetainsIdentityAndRewritesParameterConditions()
    {
        var (machine, builder, _) = AsyncSuspensionLoweringTests.Create(false, false, false);
        var visitor = CreateVisitor(machine, builder, true);
        var target = new LabelSymbolImplementation("again", machine.MoveNextMethod, machine, null, [Location.None], []);
        var parameter = Assert.Single(machine.ParameterFieldMap);
        var condition = new BoundDefaultValueExpression(parameter.Key.Type);
        var branch = new BoundConditionalGotoStatement(target, condition, false);
        Assert.Same(branch, visitor.VisitStatement(branch));

        var input = new BoundConditionalGotoStatement(target, new BoundParameterAccess(parameter.Key), false);
        var rewritten = Assert.IsType<BoundConditionalGotoStatement>(visitor.VisitStatement(input));
        Assert.Same(parameter.Value, rewritten.Condition.Symbol);
        Assert.Same(target, rewritten.Target);
        Assert.False(rewritten.JumpIfTrue);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyJumpsLeavingTheResourceScopeSelectDisposal(bool jumpIfTrue)
    {
        var (machine, builder, awaitValue) = AsyncSuspensionLoweringTests.Create(false, false, false);
        var disposal = new UseDisposalContractTests.Services();
        var (type, _) = UseDisposalContractTests.Protocol("IDisposable");
        MetadataSymbolFixture.Set(type, "get_IsReferenceType", true);
        MetadataSymbolFixture.Set(type, "get_IsValueType", false);
        disposal.Types[("System.IDisposable", null)] = type;
        var visitor = new AsyncStatementRewriter(machine, builder, true, false,
            new PortableLoopLoweringContractTests.Services(), disposal);
        var local = new SourceLocalSymbol("resource", type, false, machine.MoveNextMethod, machine, null, [], []);
        var inside = new LabelSymbolImplementation("inside", machine.MoveNextMethod, machine, null, [Location.None], []);
        var outside = new LabelSymbolImplementation("outside", machine.MoveNextMethod, machine, null, [Location.None], []);
        var unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
        var condition = new BoundDefaultValueExpression(machine.Services.GetSpecialType(SpecialType.System_Boolean));
        var body = new BoundBlockStatement([
            new BoundBlockStatement([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)], isUsing: true),
                new BoundLabeledStatement(inside, new BoundExpressionStatement(awaitValue(unit)))
            ], [local]),
            new BoundLabeledStatement(outside, new BoundReturnStatement(null))
        ]);

        visitor.Storage.Capture(body);
        Assert.Same(visitor.Storage.Find(local), Assert.Single(machine.HoistedLocalsToDispose));
        var scopes = visitor.Storage.Scopes;
        scopes.Enter([local]);
        var retained = new BoundConditionalGotoStatement(inside, condition, jumpIfTrue);
        Assert.Same(retained, visitor.VisitStatement(retained));
        Assert.Empty(disposal.Lookups);
        var exiting = new BoundConditionalGotoStatement(outside, condition, jumpIfTrue);
        Assert.NotSame(exiting, visitor.VisitStatement(exiting));
        Assert.Contains(("System.IDisposable", (string?)null), disposal.Lookups);
        scopes.Exit([local]);
    }

    private static AsyncStatementRewriter CreateVisitor(SynthesizedAsyncStateMachineTypeSymbol machine,
        SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder, bool deferred) =>
        new(machine, builder, deferred, false, new PortableLoopLoweringContractTests.Services(), new UseDisposalContractTests.Services());
}
