using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SemanticInfoCacheTests
{
    private readonly SemanticModel.SemanticInfoCache _cache = new();
    private readonly SyntaxTree _tree = SyntaxTree.ParseText("let x = 1");
    private readonly TypeSymbol _type = Named("Core", "Item");

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DiagnosticVisibilityFollowsTheLatestMapping(bool nonReporting)
    {
        var node = _tree.GetRoot();
        var type = new TypeInfo(_type, _type);
        _cache.StoreSymbol(node, new SymbolInfo(_type), !nonReporting);
        _cache.StoreType(node, type, !nonReporting);
        _cache.StoreSymbol(node, new SymbolInfo(_type), nonReporting);
        _cache.StoreType(node, type, nonReporting);
        Assert.Equal(nonReporting, _cache.IsSymbolNonReporting(node));
        Assert.True(_cache.TryGetSymbol(node, false, out var symbol));
        Assert.Same(_type, symbol.Symbol);
        Assert.True(_cache.TryGetType(node, false, out var actual));
        Assert.Same(type, actual);
        Assert.Equal(!nonReporting, _cache.TryGetSymbol(node, true, out symbol));
        Assert.Same(nonReporting ? null : _type, symbol.Symbol);
        Assert.Equal(!nonReporting, _cache.TryGetType(node, true, out actual));
        Assert.Same(nonReporting ? null : type, actual);
    }

    [Fact]
    public void RemovingAMappingClearsBothLookupPaths()
    {
        var node = _tree.GetRoot();
        _cache.StoreType(node, new TypeInfo(_type, _type), false);
        _cache.StoreSymbol(node, new SymbolInfo(_type), true);
        _cache.Remove(node);
        Assert.False(_cache.TryGetSymbol(node, false, out var symbol));
        Assert.Null(symbol.Symbol);
        Assert.False(_cache.IsSymbolNonReporting(node));
        Assert.False(_cache.TryGetType(node, false, out var type));
        Assert.Null(type);
    }

    [Fact]
    public void OnlyTypeInfoFallsBackToTheSameTreeSpanAndKind()
    {
        var root = _tree.GetRoot();
        var node = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var equivalent = node.Green.CreateRed(root, node.Position);
        Assert.NotEqual(node, equivalent);
        Assert.Equal(node.Span, equivalent.Span);
        var other = SyntaxTree.ParseText("let x = 1").GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var type = new TypeInfo(_type, _type);
        _cache.StoreType(node, type, true);
        _cache.StoreSymbol(node, new SymbolInfo(_type), false);
        Assert.False(_cache.TryGetSymbol(equivalent, false, out _));
        Assert.False(_cache.TryGetType(other, false, out _));
        Assert.False(_cache.TryGetType(equivalent, true, out _));
        Assert.True(_cache.TryGetType(equivalent, false, out var found));
        Assert.Same(type, found);
        _cache.Remove(node);
        Assert.False(_cache.TryGetType(equivalent, false, out _));
    }

    [Fact]
    public void ModelPublishesOnlyTheAcceptedBoundNodeAndItsSource()
    {
        var model = new SemanticModel(Compilation.Create("Cache", [_tree]), _tree);
        var node = _tree.GetRoot();
        var selected = new BoundTypeExpression(_type);
        var rejected = new BoundErrorExpression(_type);
        Assert.Same(selected, model.CacheBoundNodeCore(node, selected, null, true));
        Assert.Same(selected, model.CacheBoundNodeCore(node, rejected, null, false));
        Assert.Same(selected, model.TryGetCachedBoundNode(node));
        Assert.Same(node, model.GetOriginalSyntax(selected));
        Assert.Null(model.GetOriginalSyntax(rejected));
        Assert.True(model.IsCachedSymbolMappingNonReportingForTesting(node));
    }
}
