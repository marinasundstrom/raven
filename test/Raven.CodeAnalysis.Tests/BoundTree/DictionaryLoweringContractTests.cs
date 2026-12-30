using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class DictionaryLoweringContractTests
{
    private sealed class Visitor : BoundTreeRewriter
    {
        public List<object> Visits { get; } = [];
        public Dictionary<object, object> Replacements { get; } = new(ReferenceEqualityComparer.Instance);

        public override Symbol? VisitSymbol(Symbol? symbol)
        {
            if (symbol is null)
                return null;
            Visits.Add(symbol);
            return (Symbol)Replacements.GetValueOrDefault(symbol, symbol);
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is null)
                return null;
            Visits.Add(node);
            return (BoundExpression)Replacements.GetValueOrDefault(node, node);
        }
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void RewritesInSourceOrderAndKeepsComprehensionBindings(bool visitSymbols, bool filter)
    {
        var visitor = new Visitor();
        var type = Named("A", "Map");
        var target = Named("B", "OtherMap");
        var add = Make<MethodSymbol>(SymbolKind.Method, "Add");
        var other = Make<MethodSymbol>(SymbolKind.Method, "Other");
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        var keyType = Named("A", "Key");
        var valueType = Named("A", "Value");
        var key = new BoundUnitExpression(keyType);
        var value = new BoundUnitExpression(valueType);
        var spread = new BoundUnitExpression(type);
        var source = new BoundUnitExpression(type);
        var condition = filter ? new BoundUnitExpression(type) : null;
        var keySelector = new BoundUnitExpression(keyType);
        var valueSelector = new BoundUnitExpression(valueType);
        var entry = new DictionaryEntryBinding(key, value);
        var unpack = new DictionarySpreadBinding(spread);
        var comprehension = new DictionaryComprehensionBinding(source, local, condition, keySelector, valueSelector, keyType, valueType);
        ImmutableArray<DictionaryElementBinding> elements = [entry, unpack, comprehension];
        var node = new BoundDictionaryExpression(type, elements, add, BoundExpressionReason.OtherError);
        visitor.Replacements[type] = target;
        visitor.Replacements[add] = other;
        visitor.Replacements[key] = value;
        visitor.Replacements[spread] = source;
        visitor.Replacements[valueSelector] = value;
        var result = new DictionaryLowering(visitor).Lower(node, visitSymbols);

        var expected = new List<object>();
        if (visitSymbols)
            expected.Add(type);
        expected.AddRange([key, value, spread, source]);
        if (condition is not null)
            expected.Add(condition);
        expected.AddRange([keySelector, valueSelector]);
        if (visitSymbols)
            expected.Add(add);
        Assert.Equal(expected, visitor.Visits);
        Assert.Same(visitSymbols ? target : type, result.Type);
        Assert.Same(visitSymbols ? other : add, result.CollectionSymbol);
        Assert.Equal(node.Reason, result.Reason);
        var output = result.Elements.ToArray();
        Assert.Same(value, Assert.IsType<DictionaryEntryBinding>(output[0]).Key);
        Assert.Same(source, Assert.IsType<DictionarySpreadBinding>(output[1]).Expression);
        var rewritten = Assert.IsType<DictionaryComprehensionBinding>(output[2]);
        Assert.Same(source, rewritten.Source);
        Assert.Same(condition, rewritten.Condition);
        Assert.Same(local, rewritten.IterationLocal);
        Assert.Same(keySelector, rewritten.KeySelector);
        Assert.Same(value, rewritten.ValueSelector);
        Assert.Same(keyType, rewritten.KeyType);
        Assert.Same(valueType, rewritten.ValueType);
        Assert.Same(key, entry.Key);
        Assert.Same(spread, unpack.Expression);
        Assert.Same(valueSelector, comprehension.ValueSelector);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyChangedElementsAreRebuilt(bool visitSymbols)
    {
        var visitor = new Visitor();
        var type = Named("A", "Map");
        var first = new BoundUnitExpression(type);
        var second = new BoundUnitExpression(type);
        var entry = new DictionaryEntryBinding(first, first);
        var spread = new DictionarySpreadBinding(second);
        DictionaryElementBinding[] elements = [entry, spread];
        var node = new BoundDictionaryExpression(type, elements);
        var lowering = new DictionaryLowering(visitor);
        Assert.Same(node, lowering.Lower(node, visitSymbols));
        visitor.Replacements[second] = first;
        var result = lowering.Lower(node, visitSymbols);
        Assert.NotSame(node, result);
        Assert.Same(entry, result.Elements.First());
        Assert.Same(first, Assert.IsType<DictionarySpreadBinding>(result.Elements.Last()).Expression);
        Assert.Same(spread, elements[1]);
    }

    [Fact]
    public void OneShotInputCanBeReadAgainAfterLowering()
    {
        var type = Named("A", "Map");
        var spread = new DictionarySpreadBinding(new BoundUnitExpression(type));
        var count = 0;
        IEnumerable<DictionaryElementBinding> Inputs()
        {
            count++;
            yield return spread;
        }

        var node = new BoundDictionaryExpression(type, Inputs());
        var result = new DictionaryLowering(new Visitor()).Lower(node, false);
        Assert.Same(spread, Assert.Single(result.Elements));
        Assert.Same(spread, Assert.Single(result.Elements));
        Assert.Equal(1, count);
    }
}
