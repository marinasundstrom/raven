using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class BoundNodeCacheTests
{
    private readonly BoundNodeCache _cache = new();
    private readonly SyntaxNode _node = SyntaxTree.ParseText("let x = 1").GetRoot();
    private readonly NamedTypeSymbol _type = Target("Item");

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DiagnosticLookupSkipsOnlyNonReportingBindings(bool contextual)
    {
        var target = contextual ? _type : null;
        var value = Literal(_type);
        Assert.Null(_cache.Get(_node, target, false));
        _cache.Store(_node, value, target, true);
        Assert.Same(value, _cache.Get(_node, target, false));
        Assert.Null(_cache.Get(_node, target, true));
        Assert.Equal(!contextual, _cache.IsNonReporting(_node));
        _cache.Store(_node, value, target, false);
        Assert.Same(value, _cache.Get(_node, target, true));
        Assert.False(_cache.IsNonReporting(_node));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void RejectedErrorKeepsTheSelectedBindingAndDiagnosticStatus(bool contextual, bool nonReporting)
    {
        var target = contextual ? _type : null;
        var value = Literal(_type);
        _cache.Store(_node, value, target, nonReporting);
        BoundNode[] errors = [new BoundErrorExpression(_type), Literal(Make<NamedTypeSymbol>(SymbolKind.Type, "Bad", TypeKind.Error))];
        foreach (var error in errors)
        {
            var selected = _cache.Store(_node, error, target, !nonReporting);
            Assert.Same(value, selected.Bound);
            Assert.Equal(nonReporting, selected.NonReporting);
            Assert.Same(value, _cache.Get(_node, target, false));
            Assert.Same(nonReporting ? null : value, _cache.Get(_node, target, true));
            Assert.Null(_cache.Syntax.GetOriginalSyntax(error));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LatestBindingWinsForEqualQualityAndSuccessReplacesError(bool contextual)
    {
        var target = contextual ? _type : null;
        BoundNode[] values = [new BoundErrorExpression(_type), new BoundErrorExpression(_type), Literal(_type), Literal(_type)];
        foreach (var value in values)
        {
            _cache.Store(_node, value, target, false);
            Assert.Same(value, _cache.Get(_node, target, true));
            Assert.Same(_node, _cache.Syntax.GetOriginalSyntax(value));
        }
    }

    [Fact]
    public void ContextualLookupUsesSyntaxIdentityAndSymbolEquality()
    {
        var equivalent = Target("Item");
        var other = Target("Other");
        var value = Literal(_type);
        _cache.Store(_node, value, _type, false);
        Assert.Same(value, _cache.Get(_node, equivalent, false));
        Assert.Null(_cache.Get(_node, other, false));
        Assert.Null(_cache.Get(_node, null, false));
        Assert.Null(_cache.Get(SyntaxTree.ParseText("let x = 1").GetRoot(), _type, false));
        Assert.Same(_node, Assert.Single(_cache.SourceNodes));
    }

    [Fact]
    public void RemovalClearsAllTargetsAndLoweringForOnlyTheSpecifiedSyntax()
    {
        var otherNode = SyntaxTree.ParseText("let y = 2").GetRoot();
        var otherType = Target("Other");
        var ordinary = Literal(_type);
        var first = Literal(_type);
        var second = Literal(otherType);
        var lowered = Literal(_type);
        var kept = Literal(otherType);
        _cache.Store(_node, ordinary, null, true);
        _cache.Store(_node, first, _type, true);
        _cache.Store(_node, second, otherType, false);
        _cache.StoreLowered(_node, lowered);
        _cache.Store(otherNode, kept, _type, false);
        Assert.Same(lowered, _cache.GetLowered(_node));
        Assert.Same(_node, _cache.Syntax.GetSyntax(lowered));
        Assert.Same(first, _cache.Get(_node, _type, false));
        Assert.Same(second, _cache.Get(_node, otherType, true));
        _cache.Remove(_node);
        _cache.Remove(_node);
        Assert.Null(_cache.Get(_node, null, false));
        Assert.Null(_cache.Get(_node, _type, false));
        Assert.Null(_cache.Get(_node, otherType, false));
        Assert.Null(_cache.GetLowered(_node));
        Assert.False(_cache.IsNonReporting(_node));
        foreach (var removed in new[] { ordinary, first, second, lowered })
            Assert.Null(_cache.Syntax.GetSyntax(removed));
        Assert.Same(kept, _cache.Get(otherNode, _type, true));
        Assert.Same(otherNode, _cache.Syntax.GetSyntax(kept));
        Assert.Same(otherNode, Assert.Single(_cache.SourceNodes));
    }

    private static NamedTypeSymbol Target(string name)
    {
        var type = Named("Core", name);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        return type;
    }

    private static BoundLiteralExpression Literal(TypeSymbol type) =>
        new(BoundLiteralExpressionKind.NumericLiteral, 1, type);
}
