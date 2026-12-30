using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ScopeExitCleanupContractTests
{
    private static readonly TypeSymbol ValueType = Make<TypeSymbol>(SymbolKind.Type, "Value", TypeKind.Struct);

    private static LocalSymbol Local(string name)
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, name);
        Set(local, "get_Type", ValueType);
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        Set(local, "get_Locations", ImmutableArray<Location>.Empty);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return local;
    }

    private static LabelSymbol Label(string name)
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, name);
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return label;
    }

    private static BoundLocalDeclarationStatement Use(LocalSymbol local, BoundExpression? initializer = null)
        => new([new BoundVariableDeclarator(local, initializer)], true);

    private sealed class Services : ScopeExitServices
    {
        internal List<string> Events { get; } = [];

        public LocalSymbol CreateTemporary(string name, TypeSymbol type)
        {
            Events.Add(name);
            return Local(name);
        }

        public LabelSymbol CreateSkipLabel()
        {
            Events.Add("skip");
            return Label("skip");
        }

        public BoundStatement LowerCleanup(BoundVariableDeclarator resource)
        {
            Events.Add(resource.Local.Name);
            return new BoundBlockStatement([]);
        }
    }

    [Fact]
    public void NoResourcesPreservesBodyIdentity()
    {
        var body = new BoundBlockStatement([new BoundReturnStatement(null)]);
        Assert.Same(body, ScopeExitCleanupRewriter.Rewrite(new Services(), body));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReturnEvaluatesValueBeforeCleanupAndRetainsUnrelatedLocals(bool asExpression)
    {
        var services = new Services();
        var a = Local("a");
        var b = Local("b");
        var other = Local("other");
        var value = new BoundUnitExpression(ValueType);
        BoundStatement exit = asExpression
            ? new BoundExpressionStatement(new BoundReturnExpression(value, ValueType))
            : new BoundReturnStatement(value);
        var body = new BoundBlockStatement([Use(a), Use(b), exit], [a, other, b], introduceILScope: false);
        var result = Assert.IsType<BoundBlockStatement>(ScopeExitCleanupRewriter.Rewrite(services, body));
        Assert.False(result.IntroduceILScope);
        Assert.Same(other, Assert.Single(result.LocalsToDispose));
        // The transfer and the ordinary fallthrough each have their own cleanup.
        Assert.Equal(new[] { "useReturn", "b", "a", "b", "a" }, services.Events);
    }

    [Fact]
    public void CleanupPreservesSourceExpressionOfExplicitReturn()
    {
        var syntax = SyntaxTree.ParseText("func f() -> int { return 1 }").GetRoot().DescendantNodes()
            .OfType<ReturnStatementSyntax>().Single().Expression!;
        var exit = new BoundReturnStatement(new BoundUnitExpression(ValueType), syntax);
        var body = new BoundBlockStatement([Use(Local("a")), exit]);
        var rewritten = ScopeExitCleanupRewriter.Rewrite(new Services(), body);
        var finder = new ReturnFinder();
        finder.Visit(rewritten);
        Assert.Same(syntax, Assert.Single(finder.Returns).ExpressionSyntax);
    }

    private sealed class ReturnFinder : BoundTreeWalker
    {
        internal List<BoundReturnStatement> Returns { get; } = [];

        public override void VisitReturnStatement(BoundReturnStatement node) => Returns.Add(node);
    }

    [Fact]
    public void InitializerExitOnlySeesAlreadyAcquiredResources()
    {
        var services = new Services();
        var exit = new BoundReturnExpression(null, ValueType);
        var body = new BoundBlockStatement([Use(Local("a")), Use(Local("b"), exit)]);
        ScopeExitCleanupRewriter.Rewrite(services, body);
        Assert.Equal(new[] { "a", "b", "a" }, services.Events);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UntypedRecoveryOperandNeverRequestsATemporary(bool asReturn)
    {
        var services = new Services();
        var operand = new BoundNamespaceExpression(Make<NamespaceSymbol>(SymbolKind.Namespace, "Example"));
        BoundStatement tail = asReturn ? new BoundReturnStatement(operand) : new BoundExpressionStatement(operand);
        var body = new BoundBlockExpression([Use(Local("a")), tail], ValueType);
        ScopeExitCleanupRewriter.Rewrite(services, body);
        Assert.Equal(asReturn ? new[] { "a", "a" } : new[] { "a" }, services.Events);
    }

    [Fact]
    public void ValueBlockComputesItsResultBeforeReleasingItsOwnResources()
    {
        var services = new Services();
        var value = new BoundExpressionStatement(new BoundUnitExpression(ValueType));
        var body = new BoundBlockExpression([Use(Local("a")), value], ValueType, introduceILScope: false);
        var result = Assert.IsType<BoundBlockExpression>(ScopeExitCleanupRewriter.Rewrite(services, body));
        Assert.False(result.IntroduceILScope);
        Assert.Equal(new[] { "useResult", "a" }, services.Events);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ForwardBranchRetainsTheEnclosingLifetime(bool conditional)
    {
        var services = new Services();
        var target = Label("done");
        BoundStatement branch = conditional
            ? new BoundConditionalGotoStatement(target, new BoundUnitExpression(ValueType), true)
            : new BoundGotoStatement(target);
        var inner = new BoundBlockStatement([Use(Local("b")), branch]);
        var body = new BoundBlockStatement([Use(Local("a")), inner, new BoundLabeledStatement(target, new BoundBlockStatement([]))]);
        ScopeExitCleanupRewriter.Rewrite(services, body);
        Assert.Equal(conditional ? new[] { "b", "skip", "b", "a" } : new[] { "b", "b", "a" }, services.Events);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void LoopTransferLeavesOnlyLoopResources(bool isBreak, bool asExpression)
    {
        var services = new Services();
        BoundStatement transfer = (isBreak, asExpression) switch
        {
            (true, false) => new BoundBreakStatement(null),
            (false, false) => new BoundContinueStatement(null),
            (true, true) => new BoundExpressionStatement(new BoundBreakExpression(null, ValueType)),
            _ => new BoundExpressionStatement(new BoundContinueExpression(null, ValueType))
        };
        var inner = new BoundBlockStatement([Use(Local("b")), transfer]);
        var loop = new BoundForStatement(null, ForIterationInfo.ForNonGeneric(ValueType), new BoundUnitExpression(ValueType), inner);
        ScopeExitCleanupRewriter.Rewrite(services, new BoundBlockStatement([Use(Local("a")), loop]));
        Assert.Equal(new[] { "b", "b", "a" }, services.Events);
    }
}
