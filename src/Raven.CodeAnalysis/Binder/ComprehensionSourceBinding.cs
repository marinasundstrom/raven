using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ComprehensionSourceServices : ComprehensionServices
{
    TypeSymbol ErrorType { get; }
    bool HasDictionaryEntryType { get; }
    ComprehensionSource BindRange(RangeExpressionSyntax syntax);
    void CacheRange(RangeExpressionSyntax syntax, BoundExpression range);
    BoundExpression BindSource(ExpressionSyntax syntax);
    bool IsEnumerable(TypeSymbol type);
    TypeSymbol ElementType(TypeSymbol type);
    TypeSymbol ArrayType(TypeSymbol element);
    ComprehensionBody BindCollectionBody(CollectionComprehensionElementSyntax syntax, TypeSymbol item, TypeSymbol? target);
    ComprehensionBody BindDictionaryBody(DictionaryComprehensionElementSyntax syntax, TypeSymbol item, TypeSymbol? key, TypeSymbol? value);
}

internal readonly record struct ComprehensionSource(BoundExpression Expression, TypeSymbol Element);

internal static class ComprehensionSourceBinding
{
    internal static BoundExpression BindCollection(ComprehensionSourceServices services, DiagnosticBag diagnostics,
        CollectionComprehensionElementSyntax syntax, TypeSymbol? target)
    {
        var source = Bind(services, diagnostics, syntax.Source);
        if (source.Expression is BoundErrorExpression error)
            return error;

        var body = services.BindCollectionBody(syntax, source.Element, target);
        var element = body.Selector.Type ?? services.ErrorType;
        return new BoundSpreadElement(new BoundCollectionComprehensionExpression(services.ArrayType(element),
            source.Expression, body.Local, body.Condition, body.Selector, element));
    }

    internal static DictionaryComprehensionBinding BindDictionary(ComprehensionSourceServices services, DiagnosticBag diagnostics,
        DictionaryComprehensionElementSyntax syntax, TypeSymbol? key, TypeSymbol? value)
    {
        var source = Bind(services, diagnostics, syntax.Source);
        if (source.Expression is BoundErrorExpression error)
            return InvalidDictionary(services.ErrorType, error, services.CreateIterationLocal("__error", services.ErrorType, syntax), null);

        var body = services.BindDictionaryBody(syntax, source.Element, key, value);
        if (!services.HasDictionaryEntryType || body.Value is not { } selector)
            return InvalidDictionary(services.ErrorType, Mismatch(services.ErrorType), body.Local, body.Condition);

        var keyType = key is { TypeKind: not TypeKind.Error } ? key : body.Selector.Type ?? services.ErrorType;
        var valueType = value is { TypeKind: not TypeKind.Error } ? value : selector.Type ?? services.ErrorType;
        return new DictionaryComprehensionBinding(source.Expression, body.Local, body.Condition, body.Selector, selector, keyType, valueType);
    }

    private static BoundErrorExpression Mismatch(TypeSymbol type)
        => new(type, null, BoundExpressionReason.TypeMismatch);

    private static DictionaryComprehensionBinding InvalidDictionary(TypeSymbol type, BoundExpression source,
        LocalSymbol local, BoundExpression? condition)
        => new(source, local, condition, Mismatch(type), Mismatch(type), type, type);

    internal static BoundSpreadElement? BindRangeElement(ComprehensionSourceServices services, RangeExpressionSyntax syntax)
    {
        var source = services.BindRange(syntax);
        if (source.Expression is not BoundRangeExpression)
            return null;

        var local = services.CreateIterationLocal("__rangeItem", source.Element, syntax);
        var comprehension = new BoundCollectionComprehensionExpression(services.ArrayType(source.Element),
            source.Expression, local, null, new BoundLocalAccess(local), source.Element);
        services.CacheRange(syntax, source.Expression);
        return new BoundSpreadElement(comprehension);
    }

    private static ComprehensionSource Bind(ComprehensionSourceServices services, DiagnosticBag diagnostics, ExpressionSyntax syntax)
    {
        if (syntax is RangeExpressionSyntax range)
        {
            var source = services.BindRange(range);
            if (source.Expression is BoundRangeExpression)
            {
                services.CacheRange(range, source.Expression);
                return source;
            }
        }

        // Selector targets never supply a contextual type for the source.
        var expression = services.BindSource(syntax);
        if (expression is BoundErrorExpression)
            return new ComprehensionSource(expression, services.ErrorType);

        var type = expression.Type ?? services.ErrorType;
        if (!services.IsEnumerable(type))
            diagnostics.ReportSpreadSourceMustBeEnumerable(
                type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return new ComprehensionSource(expression, services.ElementType(type));
    }
}
