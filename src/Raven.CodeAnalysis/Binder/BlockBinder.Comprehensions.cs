using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DictionaryElementServices, CollectionLengthServices
{
    TypeSymbol? DictionaryElementServices.BindElementType(ExpressionSyntax syntax) => BindExpression(syntax).Type;

    void DictionaryElementServices.ReportConflict(TypeSymbol left, TypeSymbol right, SyntaxNode syntax)
        => ReportCannotConvertFromTypeToType(
            left.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            right.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            syntax.GetLocation());

    object? CollectionLengthServices.EndpointValue(BoundExpression expression)
    {
        if (expression is BoundLiteralExpression literal)
            return literal.Value;
        var status = BoundNumericConstantEvaluator.Evaluate(expression,
            node => IsCheckedContext(SemanticModel.GetSyntax(node), defaultValue: true), out var value);
        return status == BoundNumericConstantEvaluator.Status.Constant ? value : null;
    }

    TypeSymbol ComprehensionSourceServices.ErrorType => Compilation.ErrorTypeSymbol;

    bool ComprehensionSourceServices.HasDictionaryEntryType
        => Compilation.GetTypeByMetadataName("System.Collections.Generic.KeyValuePair`2") is NamedTypeSymbol;

    ComprehensionSource ComprehensionSourceServices.BindRange(RangeExpressionSyntax syntax)
    {
        var (source, element) = BindIterationRange(syntax);
        return new ComprehensionSource(source, element);
    }

    void ComprehensionSourceServices.CacheRange(RangeExpressionSyntax syntax, BoundExpression range)
        => CacheBoundNode(syntax, range);

    BoundExpression ComprehensionSourceServices.BindSource(ExpressionSyntax syntax)
    {
        var source = BindExpressionWithoutTargetType(syntax);
        return HasExpressionErrors(source) ? AsErrorExpression(source) : source;
    }

    SpreadSource ComprehensionSourceServices.Spread(TypeSymbol type) => CollectionElementInference.Spread(this, type);

    TypeSymbol CollectionElementServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    TypeSymbol? CollectionElementServices.CommonType(TypeSymbol left, TypeSymbol right)
        => TryInferBestCommonType(left, right, out var common) ? common : null;

    TypeSymbol ComprehensionSourceServices.ArrayType(TypeSymbol element) => Compilation.CreateArrayTypeSymbol(element);

    ComprehensionBody ComprehensionSourceServices.BindCollectionBody(CollectionComprehensionElementSyntax syntax,
        TypeSymbol item, TypeSymbol? target)
        => BindComprehensionBody(this, syntax, syntax.BindingKeyword, syntax.Target, item, syntax.Condition, syntax.Selector, target);

    ComprehensionBody ComprehensionSourceServices.BindDictionaryBody(DictionaryComprehensionElementSyntax syntax,
        TypeSymbol item, TypeSymbol? key, TypeSymbol? value)
        => BindComprehensionBody(this, syntax, syntax.BindingKeyword, syntax.Target, item, syntax.Condition,
            syntax.KeySelector, key, syntax.ValueSelector, value);

    BlockDeclarationState ComprehensionServices.Declarations => _declarationState;

    LocalSymbol ComprehensionServices.CreateIterationLocal(string? name, TypeSymbol type, SyntaxNode syntax)
        => CreateTempLocal(name ?? $"__item{_tempCounter++}", type, syntax);

    void ComprehensionServices.Register(IdentifierNameSyntax syntax, LocalSymbol local)
    {
        RegisterLocalForCurrentLookup(syntax.Identifier.ValueText, local);
        OnComprehensionTargetBound(syntax, local);
    }

    BoundExpression ComprehensionServices.BindPatternFilter(SyntaxToken keyword, PatternSyntax syntax, LocalSymbol local)
    {
        if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword.Kind))
            CheckPatternBindingKeyword(keyword, syntax);
        return BindPatternTest(keyword, syntax, new BoundLocalAccess(local));
    }

    BoundExpression ComprehensionServices.BindFilter(ExpressionSyntax syntax)
    {
        using var scope = PushTargetType(null);
        return BindBooleanComprehensionCondition(syntax);
    }

    BoundExpression ComprehensionServices.CombineFilters(BoundExpression pattern, BoundExpression filter)
    {
        var boolean = Compilation.GetSpecialType(SpecialType.System_Boolean);
        return BoundBinaryOperator.TryLookup(Compilation, SyntaxKind.AmpersandAmpersandToken, boolean, boolean, out var op)
            ? new BoundBinaryExpression(pattern, op, filter)
            : filter;
    }

    BoundExpression ComprehensionServices.BindSelector(ExpressionSyntax syntax, TypeSymbol? target)
        => target is null ? BindExpressionWithoutTargetType(syntax) : BindExpressionWithTargetType(syntax, target);

    BoundExpression ComprehensionServices.ConvertSelector(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target)
        => ShouldAttemptConversion(expression) && IsAssignable(target, expression.Type!, out var conversion)
            ? ApplyConversion(expression, target, conversion, syntax)
            : expression;
}
