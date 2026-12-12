using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis;

internal readonly struct DictionaryLowering(BoundTreeRewriter visitor)
{
    internal BoundDictionaryExpression Lower(BoundDictionaryExpression node, bool visitSymbols)
    {
        var type = visitSymbols ? (TypeSymbol)visitor.VisitSymbol(node.Type)! : node.Type!;
        var elements = RewriteElements(node.Elements);
        var collection = visitSymbols ? visitor.VisitSymbol(node.CollectionSymbol) : node.CollectionSymbol;
        return node.Update(type, elements, collection, node.Reason);
    }

    private IEnumerable<DictionaryElementBinding> RewriteElements(IEnumerable<DictionaryElementBinding> source)
    {
        // The binder supplies an immutable array. Snapshot a one-shot sequence only once.
        if (source is not IReadOnlyList<DictionaryElementBinding> items)
        {
            var owned = source.ToArray();
            for (var i = 0; i < owned.Length; i++)
                owned[i] = Rewrite(owned[i]);
            return owned;
        }

        DictionaryElementBinding[]? changed = null;
        for (var i = 0; i < items.Count; i++)
        {
            var original = items[i];
            var rewritten = Rewrite(original);
            if (ReferenceEquals(original, rewritten))
                continue;

            changed ??= items.ToArray();
            changed[i] = rewritten;
        }
        return changed ?? source;
    }

    private BoundExpression Input(BoundExpression expression) => visitor.VisitExpression(expression) ?? expression;

    private DictionaryElementBinding Rewrite(DictionaryElementBinding element)
    {
        switch (element)
        {
            case DictionaryEntryBinding entry:
                var key = Input(entry.Key);
                var value = Input(entry.Value);
                return ReferenceEquals(key, entry.Key) && ReferenceEquals(value, entry.Value)
                    ? entry : new DictionaryEntryBinding(key, value);
            case DictionarySpreadBinding spread:
                var expression = Input(spread.Expression);
                return ReferenceEquals(expression, spread.Expression) ? spread : new DictionarySpreadBinding(expression);
            case DictionaryComprehensionBinding comprehension:
                var source = Input(comprehension.Source);
                var condition = comprehension.Condition is { } test ? Input(test) : null;
                var keySelector = Input(comprehension.KeySelector);
                var valueSelector = Input(comprehension.ValueSelector);
                if (ReferenceEquals(source, comprehension.Source) && ReferenceEquals(condition, comprehension.Condition) &&
                    ReferenceEquals(keySelector, comprehension.KeySelector) && ReferenceEquals(valueSelector, comprehension.ValueSelector))
                    return comprehension;

                return new DictionaryComprehensionBinding(source, comprehension.IterationLocal, condition, keySelector,
                    valueSelector, comprehension.KeyType, comprehension.ValueType);
        }
        return element;
    }
}
