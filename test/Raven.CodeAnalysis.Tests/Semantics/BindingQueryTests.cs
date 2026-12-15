using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using BaseBinder = Raven.CodeAnalysis.Binder;
using LocalScope = Raven.CodeAnalysis.LocalScopeBinder;
using Model = Raven.CodeAnalysis.SemanticModel;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BindingQueryTests
{
    private readonly SyntaxTree _tree = SyntaxTree.ParseText("Read(func () => 1)");
    private readonly NamedTypeSymbol _type = Named("Lib", "Item");
    private readonly PerformanceInstrumentation _instrumentation = new();

    private Model CreateModel()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithPerformanceInstrumentation(_instrumentation);
        return new Model(Compilation.Create("Queries", [_tree], options), _tree);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void QueryCachesResultWithoutSuppressingSubsequentDiagnostics(bool query)
    {
        var model = CreateModel();
        var expression = _tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var value = new BoundTypeExpression(_type);
        var binder = new Scope(model, value);

        Assert.Same(value, query ? binder.GetOrBindForSemanticQuery(expression) : binder.GetOrBind(expression));
        Assert.Equal(query, binder.Suppressed);
        Assert.Equal(query, model.IsCachedSymbolMappingNonReportingForTesting(expression));
        Assert.False(binder.Diagnostics.IsReportingDisabled);
        Assert.Same(expression, model.GetOriginalSyntax(value));
        Assert.Same(value, binder.GetOrBind(expression));
        Assert.Equal(1, binder.Calls);
        var stats = _instrumentation.BinderReentry.CaptureSnapshot();
        Assert.Equal(2, stats.TotalInvocations);
        Assert.Equal(1, stats.TotalCacheHits);
        Assert.Equal(1, stats.TotalBindExecutions);

        binder.Forget(expression);
        Assert.Null(model.GetOriginalSyntax(value));
        Assert.False(model.IsCachedSymbolMappingNonReportingForTesting(expression));
        Assert.Same(value, binder.GetOrBind(expression));
        Assert.False(binder.Suppressed);
        Assert.Equal(2, binder.Calls);
    }

    [Fact]
    public void LambdaQueryUsesInvocationBindingAndRepairsIncompleteSignature()
    {
        var model = CreateModel();
        var lambda = _tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(owner, "get_MethodKind", MethodKind.Ordinary);
        var missing = new ErrorTypeSymbolImplementation("Missing", owner, [], []);
        var method = new SourceLambdaSymbol([], missing, owner);
        var body = new BoundTypeExpression(_type);
        var bound = new BoundFunctionExpression([], _type, body, method, _type, [], []);
        var binder = new Scope(model, body) { Lambda = lambda, Rebound = bound };

        Assert.Same(bound, binder.GetOrBindForSemanticQuery(lambda));
        Assert.Same(_type, method.ReturnType);
        Assert.Same(_type, method.DelegateType);
        Assert.Equal(1, binder.Calls);
        Assert.True(binder.Suppressed);
        Assert.False(binder.Diagnostics.IsReportingDisabled);
        var stats = _instrumentation.BinderReentry.CaptureSnapshot();
        Assert.Equal(1, stats.TotalCacheHits);
        Assert.Equal(0, stats.TotalBindExecutions);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RemovalClearsOrdinaryContextualAndLoweredBindings(bool debugging)
    {
        var model = CreateModel();
        model.IsDebuggingEnabled = debugging;
        Set(_type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(_type, "get_Arity", 0);
        var node = _tree.GetRoot();
        var ordinary = new BoundTypeExpression(_type);
        var contextual = new BoundTypeExpression(_type);
        var lowered = new BoundTypeExpression(_type);
        var binder = new Scope(model, ordinary);
        model.CacheBoundNode(node, ordinary, binder);
        model.CacheBoundNode(node, contextual, binder, _type);
        model.CacheLoweredBoundNode(node, lowered, binder);
        Assert.Same(ordinary, model.TryGetCachedBoundNode(node));
        Assert.Same(contextual, model.TryGetCachedBoundNode(node, _type));
        Assert.Same(lowered, model.TryGetCachedLoweredBoundNode(node));

        binder.Forget(node);
        Assert.Null(model.TryGetCachedBoundNode(node));
        Assert.Null(model.TryGetCachedBoundNode(node, _type));
        Assert.Null(model.TryGetCachedLoweredBoundNode(node));
        Assert.Null(model.GetSyntax(lowered));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ArrowQueryPreservesBlockContentsOrWrapsSingleExpression(bool block)
    {
        var tree = SyntaxTree.ParseText("func Read() -> int => 1");
        var arrow = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().Single();
        var model = new Model(Compilation.Create("Arrow", [tree]), tree);
        var value = new BoundTypeExpression(_type);
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var statement = new BoundExpressionStatement(value);
        BoundExpression expression = block ? new BoundBlockExpression([statement], _type, [local]) : value;
        var binder = new Scope(model, expression);

        var result = Assert.IsType<BoundBlockStatement>(binder.GetOrBind(arrow));
        var single = Assert.IsType<BoundExpressionStatement>(Assert.Single(result.Statements));
        Assert.Same(value, single.Expression);
        if (block)
        {
            Assert.Same(statement, single);
            Assert.Same(local, Assert.Single(result.LocalsToDispose));
        }
        else
        {
            Assert.Empty(result.LocalsToDispose);
        }
        Assert.Same(result, binder.GetOrBind(arrow));
        Assert.Equal(1, binder.Calls);
    }

    [Fact]
    public void MissingContextualBindingFallsBackToBindingTheLambda()
    {
        var model = CreateModel();
        var lambda = _tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var value = new BoundTypeExpression(_type);
        var binder = new Scope(model, value);

        Assert.Same(value, binder.GetOrBindForSemanticQuery(lambda));
        Assert.Equal(2, binder.Calls);
        Assert.Same(value, model.TryGetCachedBoundNode(lambda));
        Assert.Equal(1, _instrumentation.BinderReentry.CaptureSnapshot().TotalBindExecutions);
    }

    [Fact]
    public void LocalQuerySuppressesTheExecutingParentAndReusesItsBinding()
    {
        var model = CreateModel();
        var expression = _tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var value = new BoundTypeExpression(_type);
        var parent = new Scope(model, value);
        var local = new LocalScope(new LocalScope(parent));

        Assert.Same(value, local.GetOrBindForSemanticQuery(expression));
        Assert.True(parent.Suppressed);
        Assert.True(model.IsCachedSymbolMappingNonReportingForTesting(expression));
        Assert.False(parent.Diagnostics.IsReportingDisabled);
        Assert.False(local.Diagnostics.IsReportingDisabled);
        Assert.Same(value, parent.GetOrBind(expression));
        Assert.Equal(1, parent.Calls);
    }

    [Fact]
    public void UnsupportedQueryRestoresReportingOnExit()
    {
        var binder = new Scope(CreateModel(), new BoundTypeExpression(_type));
        Assert.Throws<NotSupportedException>(() => binder.GetOrBindForSemanticQuery(_tree.GetRoot()));
        Assert.False(binder.Diagnostics.IsReportingDisabled);
    }

    private sealed class Scope(Model model, BoundExpression value) : BaseBinder(null)
    {
        public override Model SemanticModel => model;
        public FunctionExpressionSyntax? Lambda { get; init; }
        public BoundFunctionExpression? Rebound { get; init; }
        public int Calls { get; private set; }
        public bool Suppressed { get; private set; }

        public override BoundExpression BindExpression(ExpressionSyntax expression)
        {
            Calls++;
            Suppressed = Diagnostics.IsReportingDisabled;
            if (expression is InvocationExpressionSyntax && Lambda is not null && Rebound is not null)
                CacheBoundNode(Lambda, Rebound);
            return value;
        }

        public void Forget(SyntaxNode node) => RemoveCachedBoundNode(node);
    }
}
