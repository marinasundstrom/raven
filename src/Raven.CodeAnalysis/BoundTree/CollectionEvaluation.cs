namespace Raven.CodeAnalysis;

internal static class CollectionEvaluation
{
    // An enumerator's protected region must begin with an empty evaluation stack.
    internal static bool MayEnumerate(BoundExpression expression)
    {
        switch (expression)
        {
            case BoundConversionExpression conversion:
                return MayEnumerate(conversion.Expression);
            case BoundParenthesizedExpression parenthesized:
                return MayEnumerate(parenthesized.Expression);
            case BoundSpreadElement:
            case BoundCollectionComprehensionExpression:
                return true;
            case BoundCollectionExpression collection:
                foreach (var item in collection.Elements)
                    if (MayEnumerate(item))
                        return true;
                break;
            case BoundDictionaryExpression dictionary:
                foreach (var entry in dictionary.Elements)
                    if (entry is not DictionaryEntryBinding pair || MayEnumerate(pair.Key) || MayEnumerate(pair.Value))
                        return true;
                break;
        }

        return false;
    }
}
