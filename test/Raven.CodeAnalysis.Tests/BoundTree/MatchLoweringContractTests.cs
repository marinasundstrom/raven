using Raven.CodeAnalysis.Syntax;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class MatchLoweringContractTests
{
    private sealed class Host : BoundTreeRewriter, MatchLoweringServices
    {
        public TypeSymbol NullType { get; } = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        public TypeSymbol ErrorType { get; } = Make<TypeSymbol>(SymbolKind.Type, "error", TypeKind.Error);
        public TypeSymbol BooleanType { get; } = Named("Core", "Boolean");
        public TypeSymbol UnitType { get; } = Named("Core", "Unit");
        public List<BoundExpression> Visits { get; } = [];
        public List<BoundExpression> Conversions { get; } = [];
        public List<LocalSymbol> Locals { get; } = [];
        public int Fallbacks { get; private set; }
        public int Labels { get; private set; }

        public LocalSymbol CreateLocal(string name, TypeSymbol type, bool isMutable)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Set(local, "get_IsMutable", isMutable);
            Locals.Add(local);
            return local;
        }

        public LabelSymbol CreateEndLabel()
        {
            Labels++;
            return Make<LabelSymbol>(SymbolKind.Label, "end");
        }

        public BoundExpression ConvertResult(BoundExpression expression, TypeSymbol type)
        {
            Assert.Same(BooleanType, type);
            Conversions.Add(expression);
            return expression;
        }

        public BoundStatement CreateFallback()
        {
            Fallbacks++;
            return new BoundThrowStatement(null, "Non-exhaustive match");
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Visits.Add(node);
            return node;
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void GuardedInputIsVisitedOnceAndOnlyImmutableLocalsAreReused(bool mutable)
    {
        var host = new Host();
        var input = new BoundLocalAccess(host.CreateLocal("value", host.BooleanType, mutable));
        var guard = new BoundDefaultValueExpression(host.BooleanType);
        var first = new BoundDefaultValueExpression(host.UnitType);
        var last = new BoundDefaultValueExpression(host.UnitType);
        var discard = new BoundDiscardPattern(host.BooleanType);
        var match = new BoundMatchStatement(input, [new(discard, guard, first), new(discard, null, last)]);

        new MatchLowering(host, host).RewriteStatement(match);

        Assert.Equal<BoundExpression>([input, guard, first, last], host.Visits);
        Assert.Equal(mutable ? 2 : 1, host.Locals.Count);
        Assert.False(host.Locals.Last().IsMutable);
        Assert.Equal(1, host.Labels);
        Assert.Equal(0, host.Fallbacks);
        Assert.Empty(host.Conversions);
    }

    [Fact]
    public void GuardedFinalDiscardStillRequiresFallback()
    {
        var host = new Host();
        var input = new BoundDefaultValueExpression(host.BooleanType);
        var guard = new BoundDefaultValueExpression(host.BooleanType);
        var result = new BoundDefaultValueExpression(host.BooleanType);
        var match = new BoundMatchExpression(input, [new(new BoundDiscardPattern(host.BooleanType), guard, result)], host.BooleanType);

        var block = new MatchLowering(host, host).RewriteExpression(match);

        Assert.Same(host.BooleanType, block.Type);
        Assert.Same(result, Assert.Single(host.Conversions));
        Assert.Equal(1, host.Fallbacks);
        Assert.True(host.Locals.Last().IsMutable);
    }

    [Fact]
    public void WrappedNeverCallKeepsTypedStoreAlongsideReturningAndTransferringArms()
    {
        var host = new Host();
        var never = Named("System.Runtime", "System.Never");
        Set(never, "get_Arity", 0);
        Set(never, "get_IsValueType", false);
        Set(never, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "System.Runtime"));
        Set(never.ContainingNamespace!, "ToMetadataName", "System");
        var stop = Make<MethodSymbol>(SymbolKind.Method, "Stop");
        Set(stop, "get_ReturnType", never);
        Set(stop, "GetReturnTypeAttributes", System.Collections.Immutable.ImmutableArray<AttributeData>.Empty);
        var call = new BoundParenthesizedExpression(new BoundInvocationExpression(stop, []));
        var converted = new BoundConversionExpression(call, host.BooleanType, default);
        var ordinary = new BoundDefaultValueExpression(host.BooleanType);
        var discard = new BoundDiscardPattern(host.BooleanType);
        var match = new BoundMatchExpression(ordinary, [
            new(discard, ordinary, ordinary),
            new(discard, ordinary, new BoundReturnExpression(ordinary, host.BooleanType)),
            new(discard, null, converted)], host.BooleanType);

        var block = new MatchLowering(host, host).RewriteExpression(match);

        var store = Assert.Single(block.Statements.OfType<BoundAssignmentStatement>());
        Assert.Same(converted, Assert.IsType<BoundLocalAssignmentExpression>(store.Expression).Right);
    }

    [Fact]
    public void LegacyUnitReturningPanicKeepsItsStatementOnlyArm()
    {
        var tree = SyntaxTree.ParseText("namespace System\npublic func Panic(message: string) { }");
        var compilation = Compilation.Create("NeoCLR.CoreProbe", [tree],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        Assert.True(BoundNodeFacts.IsTerminalRuntimeFault(method));
        var host = new Host();
        var input = new BoundDefaultValueExpression(host.BooleanType);
        var call = new BoundInvocationExpression(method, [new BoundDefaultValueExpression(method.Parameters[0].Type)]);
        var match = new BoundMatchExpression(input, [new(new BoundDiscardPattern(host.BooleanType), null, call)],
            host.BooleanType);

        var block = new MatchLowering(host, host).RewriteExpression(match);

        Assert.Contains(block.Statements.OfType<BoundExpressionStatement>(), statement => statement.Expression == call);
        Assert.Empty(block.Statements.OfType<BoundAssignmentStatement>());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BothBranchesExitWithoutAJoin(bool expression)
    {
        var host = new Host();
        var input = new BoundDefaultValueExpression(host.BooleanType);
        var exit = new BoundIfExpression(input, new BoundBreakExpression(null, host.UnitType),
            new BoundContinueExpression(null, host.UnitType));
        var arm = new BoundMatchArm(new BoundDiscardPattern(host.BooleanType), input, exit);
        var lowering = new MatchLowering(host, host);

        if (expression)
            lowering.RewriteExpression(new BoundMatchExpression(input, [arm], host.BooleanType));
        else
            lowering.RewriteStatement(new BoundMatchStatement(input, [arm]));

        Assert.Equal(0, host.Labels);
        Assert.Equal(1, host.Fallbacks);
    }
}
