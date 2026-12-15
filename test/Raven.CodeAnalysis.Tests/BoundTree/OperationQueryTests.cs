using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Ops = Raven.CodeAnalysis.Operations;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class OperationQueryTests
{
    [Fact]
    public void CachedBindingAvoidsRebindingEvenForAnArgument()
    {
        var model = Model("Print(42)");
        var argument = Single<ArgumentSyntax>(model);
        var bound = new BoundUnitExpression(Named("Core", "Unit"));
        var services = new CachedQuery(model, bound);
        var operation = model.GetOperationCore(argument, services);
        Assert.Same(argument, operation!.Syntax);
        Assert.Same(bound.Type, operation.Type);
    }

    [Fact]
    public void ReentrantCreationPreservesTheFirstPublishedInstance()
    {
        var model = Model("let value = 1");
        var node = Single<LiteralExpressionSyntax>(model);
        var services = new Query(model);
        Ops.Operation? nested = null;
        services.OnCreate = () => nested = model.GetOperationCore(node, services);

        var operation = model.GetOperationCore(node, services);

        Assert.NotNull(nested);
        Assert.Same(nested, operation);
        Assert.Same(operation, model.GetOperationCore(node, services));
        Assert.Equal(2, services.Preparations);
        Assert.Equal(2, services.Creations);
    }

    [Fact]
    public void MissingBoundNodesAndMissingOperationsCanBeRetried()
    {
        var model = Model("let value = 1");
        var node = Single<LiteralExpressionSyntax>(model);
        var services = new Query(model) { CanBind = false };
        Assert.Null(model.GetOperationCore(node, services));
        Assert.Same(node, services.Target);
        Assert.Equal(0, services.Creations);

        services.CanBind = true;
        services.CanCreate = false;
        Assert.Null(model.GetOperationCore(node, services));
        services.CanCreate = true;
        Assert.NotNull(model.GetOperationCore(node, services));
        Assert.Equal(3, services.Preparations);
        Assert.Equal(2, services.Creations);
    }

    [Fact]
    public void ArgumentBindsTheExpressionButKeepsItsOwnSyntaxAndCacheEntry()
    {
        var model = Model("Print(42)");
        var argument = Single<ArgumentSyntax>(model);
        var services = new Query(model);
        var operation = model.GetOperationCore(argument, services);
        Assert.Same(argument.Expression, services.Target);
        Assert.Same(argument, operation!.Syntax);
        Assert.NotSame(operation, model.GetOperationCore(argument.Expression, services));
    }

    [Fact]
    public void InterpolationUsesTheEnclosingString()
    {
        var model = Model("let message = \"Hello ${name}\"");
        var interpolation = Single<InterpolationSyntax>(model);
        var services = new Query(model);
        var operation = model.GetOperationCore(interpolation, services);
        Assert.Same(Assert.IsType<InterpolatedStringExpressionSyntax>(interpolation.Parent), services.Target);
        Assert.Same(interpolation, operation!.Syntax);
    }

    [Fact]
    public void PatternBindsItsNearestOwnerAndRetriesTheOriginalLookup()
    {
        var model = Model("let result = match value { 1 => match other { _ => 0 } }");
        var pattern = Single<DiscardPatternSyntax>(model);
        var services = new Query(model);
        var operation = model.GetOperationCore(pattern, services);
        Assert.Same(pattern.Ancestors().OfType<MatchExpressionSyntax>().First(), services.Owner);
        Assert.Null(services.Target);
        Assert.Same(pattern, operation!.Syntax);
        Assert.Equal(2, services.Lookups);
    }

    [Fact]
    public void UnsupportedSyntaxDoesNotBindAnUnrelatedExpression()
    {
        var model = Model("let value = 1");
        var services = new Query(model);
        Assert.Null(model.GetOperationCore(model.SyntaxTree.GetRoot(), services));
        Assert.Null(services.Target);
        Assert.Null(services.Owner);
        Assert.Equal(0, services.Creations);
    }

    private static SemanticModel Model(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        return new SemanticModel(Compilation.Create("Operations", [tree]), tree);
    }

    private static T Single<T>(SemanticModel model) where T : SyntaxNode =>
        model.SyntaxTree.GetRoot().DescendantNodes().OfType<T>().Single();

    private readonly struct CachedQuery(SemanticModel model, BoundUnitExpression cached) : OperationQueryServices
    {
        public void EnsureBindingReady() { }

        public BoundNode? Lookup(SyntaxNode node) => cached;

        public void BindOwner(SyntaxNode owner) => throw new InvalidOperationException();

        public BoundNode? Bind(SyntaxNode node) => throw new InvalidOperationException();

        public Ops.Operation? Create(SyntaxNode node, BoundNode bound) =>
            new Ops.UnitOperationImplementation(model, (BoundUnitExpression)bound, node, false);
    }

    private sealed class Query(SemanticModel model) : OperationQueryServices
    {
        private readonly BoundUnitExpression _bound = new(Named("Core", "Unit"));
        internal int Preparations;
        internal int Creations;
        internal int Lookups;
        internal bool CanBind = true;
        internal bool CanCreate = true;
        internal Action? OnCreate;
        internal SyntaxNode? Target;
        internal SyntaxNode? Owner;

        public void EnsureBindingReady() => Preparations++;

        public BoundNode? Lookup(SyntaxNode node)
        {
            Lookups++;
            return Owner is not null && node is PatternSyntax ? _bound : null;
        }

        public void BindOwner(SyntaxNode owner) => Owner = owner;

        public BoundNode? Bind(SyntaxNode node)
        {
            Target = node;
            return CanBind ? _bound : null;
        }

        public Ops.Operation? Create(SyntaxNode node, BoundNode bound)
        {
            Creations++;
            var callback = OnCreate;
            OnCreate = null;
            callback?.Invoke();
            Assert.Same(_bound, bound);
            return CanCreate ? new Ops.UnitOperationImplementation(model, _bound, node, false) : null;
        }
    }
}
