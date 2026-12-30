using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CollectionLengthServices
{
    object? EndpointValue(BoundExpression expression);
}

internal static class CollectionLength
{
    // A single integral range can span all 2^64 values. Widen before subtracting.
    internal static Int128? Measure(CollectionLengthServices services, IReadOnlyList<BoundExpression> elements)
    {
        Int128 count = 0;
        for (var i = 0; i < elements.Count; i++)
        {
            switch (elements[i])
            {
                case BoundSpreadElement { Expression.Type: ArrayTypeSymbol { FixedLength: int length, Rank: 1 } }:
                    count += length;
                    break;
                case BoundSpreadElement { Expression: BoundCollectionComprehensionExpression comprehension }:
                    if (RangeLength(services, comprehension) is not { } size)
                        return null;
                    count += size;
                    break;
                case BoundSpreadElement or BoundCollectionComprehensionExpression:
                    return null;
                default:
                    count++;
                    break;
            }
        }
        return count;
    }

    private static Int128? RangeLength(CollectionLengthServices services, BoundCollectionComprehensionExpression comprehension)
    {
        if (comprehension.Condition is not null ||
            comprehension.Source is not BoundRangeExpression range ||
            comprehension.Selector is not BoundLocalAccess selector ||
            !SymbolEqualityComparer.Default.Equals(selector.Local, comprehension.IterationLocal) ||
            range.Left is not { IsFromEnd: false } left || range.Right is not { IsFromEnd: false } right)
            return null;

        var first = services.EndpointValue(left.Value);
        var last = services.EndpointValue(right.Value);
        if ((first is char) != (last is char) ||
            !NumericInterval.TryGetValue(first, out var start) || !NumericInterval.TryGetValue(last, out var end))
            return null;

        if (end < start)
            return 0;
        return range.IsUpperExclusive ? end - start : end - start + 1;
    }
}
