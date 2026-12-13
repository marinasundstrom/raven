using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BlockLoweringContractTests
{
    private sealed class Host : BoundTreeRewriter, BlockLoweringServices
    {
        public TypeSymbol UnitType { get; } = Named("Core", "Unit");
        public List<BoundNode> Visits { get; } = [];
        public List<LabelSymbol> Labels { get; } = [];
        public BoundExpression? Replacement { get; init; }

        public BlockLowering Pass => new(this, this);

        public BoundBlockStatement Lower(BoundBlockStatement block, bool exceptionHandling = true)
        {
            var runtime = Make<UseLoweringServices>(SymbolKind.Type, "runtime");
            Set(runtime, "get_UnitTypeSymbol", UnitType);
            var creation = new ObjectCreationLowering(this, Make<ObjectCreationLoweringServices>(SymbolKind.Type, "creation"),
                Make<BinaryOperatorServices>(SymbolKind.Type, "operators"));
            var disposal = new UseDeclarationLowering(runtime, UseDisposalMode.Synchronous);
            return Pass.Lower(block, creation, disposal, false, exceptionHandling);
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            Visits.Add(node!);
            return Replacement ?? node;
        }

        public override BoundStatement VisitStatement(BoundStatement statement)
        {
            Visits.Add(statement);
            return statement;
        }

        public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
        {
            Visits.Add(node);
            return node;
        }

        public LabelSymbol CreateBranchLabel(string prefix)
        {
            var label = Make<LabelSymbol>(SymbolKind.Label, prefix);
            Labels.Add(label);
            return label;
        }

        public PropagateLowering RewritePropagation(BoundPropagateExpression node)
        {
            Visits.Add(node);
            return new PropagateLowering([new BoundReturnStatement(null)], node.Operand);
        }

        public LocalSymbol CreateLocal(string name, TypeSymbol type, bool isMutable) => throw new NotSupportedException();
        public Conversion Classify(TypeSymbol source, TypeSymbol target, bool includeUserDefined) => throw new NotSupportedException();
        public BoundExpression ConvertIfNeeded(BoundExpression expression, TypeSymbol target) => throw new NotSupportedException();
    }

    [Fact]
    public void EmptyAndUnchangedBlocksKeepIdentityAndEvaluationOrder()
    {
        var host = new Host();
        var empty = new BoundBlockStatement([]);
        Assert.Same(empty, host.Lower(empty));
        var value = new BoundUnitExpression(host.UnitType);
        var exit = new BoundReturnStatement(null);
        var block = new BoundBlockStatement([new BoundExpressionStatement(value), exit]);
        Assert.Same(block, host.Lower(block));
        Assert.Equal<BoundNode>([value, exit], host.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ChangedExpressionPreservesScopeAndCleanupOwnership(bool exceptionHandling)
    {
        var replacement = new BoundDefaultValueExpression(Named("Core", "Result"));
        var host = new Host { Replacement = replacement };
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var value = new BoundUnitExpression(host.UnitType);
        var block = new BoundBlockStatement([new BoundExpressionStatement(value)], [local], false);
        var output = host.Lower(block, exceptionHandling);
        Assert.Same(replacement, Assert.IsType<BoundExpressionStatement>(Assert.Single(output.Statements)).Expression);
        Assert.Same(local, Assert.Single(output.LocalsToDispose));
        Assert.False(output.IntroduceILScope);
        Assert.Same(value, Assert.IsType<BoundExpressionStatement>(Assert.Single(block.Statements)).Expression);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnchangedUseStillTransfersCleanupToTheSelectedPass(bool exceptionHandling)
    {
        var host = new Host();
        var local = Make<LocalSymbol>(SymbolKind.Local, "pin");
        var type = Named("Core", "System.Object");
        Set(type, "get_SpecialType", SpecialType.System_Object);
        Set(local, "get_Type", type);
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        Set(local, "get_Locations", ImmutableArray<Location>.Empty);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var item = new BoundVariableDeclarator(local, null, fixedPinnedLocal: local);
        var block = new BoundBlockStatement([new BoundLocalDeclarationStatement([item], true)], [local], false);
        var output = host.Lower(block, exceptionHandling);
        Assert.False(output.IntroduceILScope);
        if (exceptionHandling)
            Assert.Empty(output.LocalsToDispose);
        else
            Assert.Same(local, Assert.Single(output.LocalsToDispose));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConditionalVisitsEachPresentBranchOnce(bool hasElse)
    {
        var host = new Host();
        var condition = new BoundDefaultValueExpression(Named("Core", "Boolean"));
        var yes = new BoundReturnStatement(null);
        var no = hasElse ? new BoundReturnStatement(null) : null;
        Assert.NotNull(host.Pass.LowerIf(new BoundIfStatement(condition, yes, no)));
        Assert.Equal<BoundNode>(hasElse ? [condition, yes, no!] : [condition, yes], host.Visits);
        Assert.Equal(hasElse ? 2 : 1, host.Labels.Distinct().Count());
    }

    [Fact]
    public void PropagatingConditionIsRevisitedOnlyAfterExtractingTheSuccessValue()
    {
        var host = new Host();
        var type = Named("Core", "Boolean");
        var success = new BoundDefaultValueExpression(type);
        var condition = new BoundPropagateExpression(success, type, null, type,
            Make<MethodSymbol>(SymbolKind.Method, "None"), "Some", "None", false);
        var yes = new BoundReturnStatement(null);
        var no = new BoundReturnStatement(null);
        var output = host.Pass.LowerIf(new BoundIfStatement(condition, yes, no));
        Assert.Equal<BoundNode>([condition, output!], host.Visits);
        var branch = Assert.Single(Assert.IsType<BoundBlockStatement>(output).Statements.OfType<BoundIfStatement>());
        Assert.Same(success, branch.Condition);
        Assert.Same(yes, branch.ThenNode);
        Assert.Same(no, branch.ElseNode);
    }
}
