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
