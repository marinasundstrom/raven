using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DictionaryElementServices : ComprehensionSourceServices, CollectionElementServices
{
    TypeSymbol? BindElementType(ExpressionSyntax syntax);
    void ReportConflict(TypeSymbol left, TypeSymbol right, SyntaxNode syntax);
}

internal readonly record struct DictionaryElementTypes(TypeSymbol Key, TypeSymbol Value);

internal static class DictionaryElementInference
{
    internal static DictionaryElementTypes? Infer(DictionaryElementServices services, DiagnosticBag diagnostics,
        SeparatedSyntaxList<CollectionElementSyntax> elements)
    {
        if (elements.Count == 0)
            return null;

        var pairs = new DictionaryElementTypes[elements.Count];
        for (var i = 0; i < pairs.Length; i++)
        {
            switch (elements[i])
            {
                case DictionaryElementSyntax entry:
                    pairs[i] = Entry(services, entry.Key, entry.Value);
                    break;
                case DictionarySpreadElementSyntax single:
                    pairs[i] = Entry(services, single.Key, single.Value);
                    break;
                case SpreadElementSyntax spread:
                    var source = services.BindElementType(spread.Expression);
                    if (Spread(source) is not { } pair)
                    {
                        diagnostics.ReportSpreadSourceMustBeEnumerable(
                            source?.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? "error",
                            spread.Expression.GetLocation());
                        return null;
                    }
                    pairs[i] = pair;
                    break;
                case DictionaryComprehensionElementSyntax comprehension:
                    var body = ComprehensionSourceBinding.BindDictionary(services, diagnostics, comprehension, null, null);
                    pairs[i] = new(body.KeyType, body.ValueType);
                    break;
                default:
                    return null;
            }
        }

        // Bind in source order, then diagnose key conflicts before value conflicts.
        var first = elements[0];
        if (Merge(services, pairs, first, keys: true) is not { } key)
            return null;
        if (Merge(services, pairs, first, keys: false) is not { } value)
            return null;
        return new DictionaryElementTypes(key, value);
    }

    private static DictionaryElementTypes Entry(DictionaryElementServices services, ExpressionSyntax key, ExpressionSyntax value)
        => new(services.BindElementType(key) ?? services.ErrorType, services.BindElementType(value) ?? services.ErrorType);

    private static TypeSymbol? Merge(DictionaryElementServices services, DictionaryElementTypes[] pairs, SyntaxNode first, bool keys)
    {
        var initial = keys ? pairs[0].Key : pairs[0].Value;
        var inferred = initial;
        for (var i = 1; i < pairs.Length; i++)
        {
            var next = keys ? pairs[i].Key : pairs[i].Value;
            if (services.CommonType(inferred, next) is not { } common)
            {
                services.ReportConflict(inferred, next, first);
                return null;
            }
            inferred = common;
        }

        if (inferred.SpecialType is SpecialType.System_Object or SpecialType.System_ValueType ||
            inferred.TypeKind == TypeKind.Interface)
        {
            var other = pairs.Length == 1 ? initial : keys ? pairs[1].Key : pairs[1].Value;
            services.ReportConflict(initial, other, first);
            return null;
        }
        return inferred;
    }

    internal static DictionaryElementTypes? Spread(TypeSymbol? source)
    {
        if (source is ArrayTypeSymbol array)
            return Pair(array.ElementType);
        if (source is not NamedTypeSymbol named)
            return null;
        if (EnumerablePair(named) is { } direct)
            return direct;
        foreach (var contract in named.AllInterfaces)
        {
            if (EnumerablePair(contract) is { } inherited)
                return inherited;
        }
        return null;
    }

    private static DictionaryElementTypes? EnumerablePair(NamedTypeSymbol type)
    {
        if (type.OriginalDefinition is not NamedTypeSymbol definition ||
            definition.ToFullyQualifiedMetadataName() != "System.Collections.Generic.IEnumerable`1")
            return null;
        var arguments = type.TypeArguments;
        return arguments.Length == 1 ? Pair(arguments[0]) : null;
    }

    private static DictionaryElementTypes? Pair(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named || named.OriginalDefinition is not NamedTypeSymbol definition ||
            definition.ToFullyQualifiedMetadataName() != "System.Collections.Generic.KeyValuePair`2")
            return null;
        var arguments = named.TypeArguments;
        return arguments.Length == 2 ? new DictionaryElementTypes(arguments[0], arguments[1]) : null;
    }
}
