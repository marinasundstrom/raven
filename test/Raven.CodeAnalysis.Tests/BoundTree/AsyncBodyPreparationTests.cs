using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncBodyPreparationTests
{
    private readonly PortableLoopLoweringContractTests.Services _operators = new();
    private readonly UseDisposalContractTests.Services _disposal = new();

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void PreparationRespectsSuspensionAndDisposalOwnership(bool runtimeAsync, bool hasUse)
    {
        var (machine, _, awaitValue) = AsyncSuspensionLoweringTests.Create(false, true, false);
        var visitor = new Preparation(machine.AsyncMethod, _disposal);
        var last = new BoundExpressionStatement(awaitValue(machine.AsyncMethod.ReturnType));
        var body = new BoundBlockStatement([last]);
        if (hasUse)
        {
            var (type, _) = UseDisposalContractTests.Protocol("IDisposable");
            MetadataSymbolFixture.Set(type, "get_IsReferenceType", false);
            MetadataSymbolFixture.Set(type, "get_IsValueType", true);
            _disposal.Types[("System.IDisposable", null)] = type;
            var local = new SourceLocalSymbol("item", type, false, machine.AsyncMethod, machine, null, [], []);
            var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, null)], isUsing: true);
            body = new BoundBlockStatement([declaration, last], [local]);
        }

        var prepared = visitor.Rewrite(body, _operators, runtimeAsync, useExceptionHandling: true);
        Assert.Equal(!hasUse, visitor.LoweredBlock);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(prepared));
        Assert.Equal(hasUse && !runtimeAsync, AsyncCleanupAnalysis.Inspect(prepared).HasUsingDeclaration);
        Assert.Equal(hasUse, AsyncCleanupAnalysis.Inspect(prepared).DeferCompletion);
        Assert.Equal(hasUse, AsyncCleanupAnalysis.Inspect(body).HasUsingDeclaration);
        if (!runtimeAsync)
            Assert.Same(last.Expression, Assert.IsType<BoundReturnStatement>(prepared.Statements.Last()).Expression);
    }

    [Theory]
    [InlineData(SyntaxKind.PlusToken, true)]
    [InlineData(SyntaxKind.AmpersandAmpersandToken, false)]
    [InlineData(SyntaxKind.BarBarToken, false)]
    public void OnlyEagerOperatorsCaptureValuesBeforeRightOperandSuspends(SyntaxKind kind, bool eager)
    {
        var (machine, _, awaitValue) = AsyncSuspensionLoweringTests.Create(false, true, false);
        var visitor = new Preparation(machine.AsyncMethod, _disposal);
        var type = _operators.GetSpecialType(eager ? SpecialType.System_Int32 : SpecialType.System_Boolean);
        Assert.True(BoundBinaryOperator.TryLookup(_operators, kind, type, type, out var op));
        var left = new BoundDefaultValueExpression(type);
        var right = awaitValue(type);
        var binary = new BoundBinaryExpression(left, op, right);
        var result = visitor.VisitExpression(binary);
        Assert.Same(type, result.Type);
        Assert.True(BoundAwaitAnalysis.ContainsAwait(result));
        if (!eager)
        {
            Assert.Same(binary, result);
            return;
        }

        var block = Assert.IsType<BoundBlockExpression>(result);
        var locals = block.Statements.OfType<BoundLocalDeclarationStatement>().SelectMany(s => s.Declarators).ToArray();
        Assert.Same(left, locals[0].Initializer);
        Assert.Same(right, locals[1].Initializer);
        Assert.All(locals, local => Assert.Same(machine.AsyncMethod, local.Local.ContainingSymbol));
        Assert.NotEqual(locals[0].Local.Name, locals[1].Local.Name);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndependentMatchesKeepTheirOwnBranchTargets(bool hasLabelOwner)
    {
        var (machine, _, _) = AsyncSuspensionLoweringTests.Create(false, true, false);
        var visitor = new Preparation(machine.AsyncMethod, _disposal, hasLabelOwner);
        var match = new BoundMatchStatement(new BoundDefaultValueExpression(machine.AsyncMethod.ReturnType), []);
        var first = Target();
        var second = Target();
        Assert.NotEqual(first.Name, second.Name);
        Assert.Same(machine.AsyncMethod, first.ContainingSymbol);

        LabelSymbol Target()
        {
            var block = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(match));
            var jump = Assert.Single(block.Statements.OfType<BoundGotoStatement>());
            var destination = Assert.Single(block.Statements.OfType<BoundLabeledStatement>());
            Assert.Same(destination.Label, jump.Target);
            return jump.Target;
        }
    }

    private sealed class Preparation(MethodSymbol owner, UseLoweringServices disposal, bool hasLabelOwner = true) : AsyncBodyPreparation(owner, disposal)
    {
        internal bool LoweredBlock { get; private set; }

        protected override BoundBlockStatement LowerBlock(BoundBlockStatement block)
        {
            LoweredBlock = true;
            return block;
        }

        protected override BoundExpression LowerExpression(BoundExpression expression) => expression;

        protected override BoundStatement LowerStatement(BoundStatement statement)
        {
            LabelSymbol label = hasLabelOwner
                ? new LabelSymbolImplementation("exit", Owner, Owner.ContainingType, null, [Location.None], [])
                : MetadataSymbolFixture.Make<LabelSymbol>(SymbolKind.Label, "exit");
            if (!hasLabelOwner)
                MetadataSymbolFixture.Set(label, "get_Locations", ImmutableArray.Create(Location.None));
            return new BoundBlockStatement([new BoundGotoStatement(label), new BoundLabeledStatement(label, new BoundBlockStatement([]))]);
        }
    }
}
