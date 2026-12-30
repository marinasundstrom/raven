using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Globalization;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DictionaryPatternServices
{
    TypeSymbol ErrorType { get; }
    NamedTypeSymbol? ResolveReceiver(TypeSymbol type, bool matching);
    BoundExpression BindKey(ExpressionSyntax syntax, TypeSymbol keyType);
    bool IsChecked(BoundExpression expression);
    BoundPattern BindValue(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword);
    BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type);
    void ReportInvalidDeconstruction(TypeSymbol type, Location location);
}

internal static class DictionaryPatternBinding
{
    // A null keyword denotes matching. SyntaxKind.None assigns to existing storage.
    internal static BoundDictionaryPattern Bind(DictionaryPatternServices services, DiagnosticBag diagnostics,
        DictionaryPatternSyntax syntax, TypeSymbol input, SyntaxKind? keyword)
    {
        var receiver = services.ResolveReceiver(keyword is null ? input.GetNonNullableType() : input, keyword is null);
        if (receiver is null)
        {
            if (keyword is not null)
                services.ReportInvalidDeconstruction(input, syntax.GetLocation());
            else if (input.TypeKind != TypeKind.Error)
                diagnostics.ReportDictionaryPatternRequiresDictionaryType(
                    input.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        }

        var keyType = receiver?.TypeArguments[0] ?? services.ErrorType;
        var valueType = receiver?.TypeArguments[1] ?? services.ErrorType;
        var entries = syntax.Entries;
        var bound = ImmutableArray.CreateBuilder<BoundDictionarySubpattern>(entries.Count);
        var seen = entries.Count > 1 ? new HashSet<object?>() : null;
        Func<BoundExpression, bool>? isChecked = seen is null ? null : services.IsChecked;
        foreach (var entry in entries)
        {
            var key = services.BindKey(entry.Key, keyType);
            var pattern = services.BindValue(entry.Pattern, valueType, keyword);
            bound.Add(new BoundDictionarySubpattern(key, pattern));
            if (seen is not null && TryGetConstant(key, isChecked!, out var value) && !seen.Add(value))
                diagnostics.ReportDuplicateDictionaryKey(FormatKey(value), entry.Key.GetLocation());
        }

        var designator = keyword is null ? services.BindDesignation(syntax.Designation, input) : null;
        return new BoundDictionaryPattern(input, receiver ?? services.ErrorType, keyType, valueType, designator,
            bound.MoveToImmutable(), receiver is null ? BoundExpressionReason.TypeMismatch : BoundExpressionReason.None);
    }

    private static bool TryGetConstant(BoundExpression key, Func<BoundExpression, bool> isChecked, out object? value)
    {
        // Preserve the boxed value, but never look through a user-defined conversion.
        while (key is BoundConversionExpression conversion && !conversion.IsUserDefined &&
            (conversion.Conversion.IsBoxing || conversion.Conversion.IsReference))
            key = conversion.Expression;

        return BoundNumericConstantEvaluator.Evaluate(key, isChecked, out value) == BoundNumericConstantEvaluator.Status.Constant;
    }

    private static string FormatKey(object? value) => value switch
    {
        null => "null",
        IFormattable formattable => formattable.ToString(null, CultureInfo.InvariantCulture),
        _ => value.ToString() ?? string.Empty
    };
}
