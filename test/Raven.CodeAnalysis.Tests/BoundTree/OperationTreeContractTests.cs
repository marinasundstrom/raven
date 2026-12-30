using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Ops = Raven.CodeAnalysis.Operations;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class OperationTreeContractTests
{
    [Fact]
    public void LiteralKeepsSemanticModelAndAllowsNull()
    {
        var tree = SyntaxTree.ParseText("let x = null");
        var compilation = Compilation.Create("Operations", [tree]);
        var model = new SemanticModel(compilation, tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var type = Named("Core", "Item");
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
        Ops.LiteralOperation operation = new Ops.LiteralOperationImplementation(model, literal, syntax, false);

        Assert.Same(compilation, operation.SemanticModel.Compilation);
        Assert.Same(tree, operation.SemanticModel.SyntaxTree);
        Assert.Same(syntax, operation.Syntax);
        Assert.Same(type, operation.Type);
        Assert.Equal(Ops.OperationKind.Literal, operation.Kind);
        Assert.False(operation.IsImplicit);
        Assert.Null(operation.Value);
        Assert.Null(operation.Parent);
        Assert.Empty(operation.ChildOperations);
    }

    [Theory]
    [InlineData(typeof(Ops.LiteralOperation), "Value")]
    [InlineData(typeof(Ops.ConstantPatternOperation), "ConstantValue")]
    public void NullableConstantsAreAnnotatedForConsumers(Type contract, string name)
    {
        var property = contract.GetProperty(name)!;
        Assert.Equal(NullabilityState.Nullable, new NullabilityInfoContext().Create(property).ReadState);
    }

    [Fact]
    public void ParentLinksAreEstablishedOnceWhenChildrenAreRead()
    {
        var model = Model();
        var leaf = new Ops.UnitOperationImplementation(model, new BoundUnitExpression(Named("Core", "Unit")),
            model.SyntaxTree.GetRoot(), false);
        var parent = new Composite(model, [leaf]);
        Assert.Equal(0, parent.Reads);
        Assert.Null(leaf.Parent);
        Parallel.For(0, 16, _ =>
        {
            Assert.Same(leaf, Assert.Single(parent.ChildOperations));
            Assert.Same(parent, leaf.Parent);
        });
        Assert.Equal(1, parent.Reads);
    }

    [Fact]
    public void VisitorsWalkInOrderAndRewriterPreservesIdentity()
    {
        var model = Model();
        var type = Named("Core", "Item");
        var syntax = model.SyntaxTree.GetRoot();
        var first = new Ops.DefaultValueOperationImplementation(model, new BoundDefaultValueExpression(type), syntax, false);
        var next = new Ops.ConditionalAccessInstanceOperationImplementation(model, new BoundConditionalReceiverExpression(type), syntax);
        Assert.True(next.IsImplicit);
        var root = new Composite(model, [first, next]);
        var visitor = new Recorder();
        root.Accept(visitor);
        Assert.Equal(new[] { Ops.OperationKind.Block, Ops.OperationKind.DefaultValue,
            Ops.OperationKind.ConditionalAccessInstance }, visitor.Kinds);
        Assert.Equal(3, root.Accept(new Counter()));
        Assert.Same(root, new Ops.OperationRewriter().Visit(root));
    }

    [Fact]
    public void SymbolReferencePreservesCovarianceAndDeclaredType()
    {
        var model = Model();
        var type = Named("Core", "Item");
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_Type", type);
        Ops.FieldReferenceOperation operation = new Ops.FieldReferenceOperationImplementation(model,
            new BoundFieldAccess(field), model.SyntaxTree.GetRoot(), false);
        Ops.SymbolReferenceOperation<Symbol> reference = operation;
        Assert.Same(field, reference.Symbol);
        Assert.Same(field, operation.Field);
        Assert.Same(type, reference.Type);
        Assert.Empty(reference.ChildOperations);
    }

    [Fact]
    public void TypedVisitorsDistinguishStatementsAndExpressionsWithTheSameContract()
    {
        var model = Model();
        var syntax = model.SyntaxTree.GetRoot();
        var statement = new Ops.BreakOperationImplementation(model, new BoundBreakStatement(null), syntax, false);
        var expression = new Ops.BreakExpressionOperationImplementation(model,
            new BoundBreakExpression(null, Named("Core", "Never")), syntax, false);
        // Composite has the Block kind but does not implement BlockOperation.
        var root = new Composite(model, [statement, expression]);
        var walker = new BreakWalker();
        walker.Visit(root);
        Assert.Equal(new[] { "statement", "expression" }, walker.Seen);

        var visitor = new BreakVisitor();
        Assert.Equal("statement", statement.Accept(visitor));
        Assert.Equal("expression", visitor.Visit(expression));
        Assert.Equal("fallback", visitor.Visit(root));

        var rewriter = new DropBreakExpression();
        Assert.Same(statement, rewriter.Visit(statement));
        Assert.Null(rewriter.Visit(expression));
    }

    [Fact]
    public void BothVisitorsExposeTypedHooksForEverySpecificKind()
    {
        foreach (var kind in Enum.GetValues<Ops.OperationKind>())
        {
            if (kind == Ops.OperationKind.None)
                continue;

            var name = "Visit" + kind;
            var action = typeof(Ops.OperationVisitor).GetMethod(name)!;
            var function = typeof(Ops.OperationVisitor<int>).GetMethod(name)!;
            Assert.True(action.IsVirtual && !action.IsFinal, name);
            Assert.True(function.IsVirtual && !function.IsFinal, name);
            Assert.Equal(typeof(void), action.ReturnType);
            Assert.Equal(typeof(int), function.ReturnType);
            var contract = Assert.Single(action.GetParameters()).ParameterType;
            Assert.True(contract.IsInterface && typeof(Ops.Operation).IsAssignableFrom(contract), name);
            Assert.Equal(contract, Assert.Single(function.GetParameters()).ParameterType);
        }
    }

    private sealed class BreakWalker : Ops.OperationWalker
    {
        internal List<string> Seen { get; } = [];

        public override void VisitBreak(Ops.BreakOperation operation) => Seen.Add("statement");

        public override void VisitBreakExpression(Ops.BreakOperation operation) => Seen.Add("expression");
    }

    private sealed class BreakVisitor : Ops.OperationVisitor<string>
    {
        public override string VisitBreak(Ops.BreakOperation operation) => "statement";

        public override string VisitBreakExpression(Ops.BreakOperation operation) => "expression";

        public override string DefaultVisit(Ops.Operation operation) => "fallback";
    }

    private sealed class DropBreakExpression : Ops.OperationRewriter
    {
        public override Ops.Operation? VisitBreakExpression(Ops.BreakOperation operation) => null;
    }

    [Fact]
    public void DesignatorsKeepTheLocalAndDistinguishDiscardsFromPatterns()
    {
        var model = Model();
        var syntax = model.SyntaxTree.GetRoot();
        var type = Named("Core", "Item");
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", type);
        var variable = new Ops.SingleVariableDesignatorOperationImplementation(model,
            new BoundSingleVariableDesignator(local, BoundExpressionReason.None), syntax, false);
        var discard = new Ops.DiscardDesignatorOperationImplementation(model,
            new BoundDiscardDesignator(type, BoundExpressionReason.None), syntax, true);
        var pattern = new Ops.DiscardPatternOperationImplementation(model,
            new BoundDiscardPattern(type, BoundExpressionReason.None), syntax, false);
        var root = new Composite(model, [variable, discard, pattern]);

        var visitor = new PatternLeafVisitor();
        visitor.Visit(root);
        Assert.Same(local, visitor.Local);
        Assert.Equal(new[] { "binding", "discard designator", "discard pattern" }, visitor.Seen);
        Assert.True(discard.IsImplicit);
        Assert.False(pattern.IsImplicit);
        Assert.All(root.ChildOperations, child =>
        {
            Assert.Same(type, child.Type);
            Assert.Same(root, child.Parent);
            Assert.Empty(child.ChildOperations);
        });
    }

    private sealed class PatternLeafVisitor : Ops.OperationWalker
    {
        internal List<string> Seen { get; } = [];

        internal LocalSymbol? Local { get; private set; }

        public override void VisitSingleVariableDesignator(Ops.SingleVariableDesignatorOperation operation)
        {
            Local = operation.Local;
            Seen.Add("binding");
        }

        public override void VisitDiscardDesignator(Ops.DiscardDesignatorOperation operation) => Seen.Add("discard designator");

        public override void VisitDiscardPattern(Ops.DiscardPatternOperation operation) => Seen.Add("discard pattern");
    }

    private static SemanticModel Model()
    {
        var tree = SyntaxTree.ParseText("");
        return new SemanticModel(Compilation.Create("Operations", [tree]), tree);
    }

    private sealed class Composite(SemanticModel model, ImmutableArray<Ops.Operation> children)
        : Ops.OperationBase(model, Ops.OperationKind.Block, model.SyntaxTree.GetRoot(), null, false)
    {
        internal int Reads;

        protected override ImmutableArray<Ops.Operation> GetChildrenCore()
        {
            Interlocked.Increment(ref Reads);
            return children;
        }
    }

    private sealed class Recorder : Ops.OperationVisitor
    {
        internal List<Ops.OperationKind> Kinds { get; } = [];

        public override void DefaultVisit(Ops.Operation operation)
        {
            Kinds.Add(operation.Kind);
            base.DefaultVisit(operation);
        }
    }

    private sealed class Counter : Ops.OperationVisitor<int>
    {
        public override int DefaultVisit(Ops.Operation operation) =>
            1 + operation.ChildOperations.Sum(Visit);
    }
}
