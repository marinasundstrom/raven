using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DictionaryPatternServices
{
    TypeSymbol DictionaryPatternServices.ErrorType => Compilation.ErrorTypeSymbol;

    NamedTypeSymbol? DictionaryPatternServices.ResolveReceiver(TypeSymbol type)
        => type is NamedTypeSymbol named && TryGetDictionaryInterfaceInfo(named, out var receiver, out _, out _)
            ? receiver : null;

    BoundExpression DictionaryPatternServices.BindKey(ExpressionSyntax syntax, TypeSymbol keyType)
    {
        if (keyType.TypeKind == TypeKind.Error)
            return BindExpression(syntax);

        var key = BindExpressionWithTargetType(syntax, keyType);
        if (key.Type is not { TypeKind: not TypeKind.Error } type || !ShouldAttemptConversion(key))
            return key;

        if (IsAssignable(keyType, type, out var conversion))
            return ApplyConversion(key, keyType, conversion, syntax);

        ReportCannotConvertFromTypeToType(
            type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            keyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            syntax.GetLocation());
        return key;
    }

    bool DictionaryPatternServices.IsChecked(BoundExpression expression)
        => IsCheckedContext(SemanticModel.GetSyntax(expression), defaultValue: true);

    BoundPattern DictionaryPatternServices.BindValue(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword)
        => keyword is { } binding
            ? BindPatternForAssignment(syntax, type, syntax, binding)
            : BindPattern(syntax, type);

    BoundDesignator? DictionaryPatternServices.BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
        => BindWholePatternDesignation(syntax, type);

    void DictionaryPatternServices.ReportInvalidDeconstruction(TypeSymbol type, Location location)
        => _diagnostics.ReportDictionaryDeconstructionRequiresDictionaryType(GetPatternTypeDisplay(type), location);
}
