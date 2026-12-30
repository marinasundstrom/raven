using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DictionaryExpressionServices, CollectionLengthServices
{
    NamedTypeSymbol? DictionaryExpressionServices.InterfaceProvider(TypeSymbol key, TypeSymbol value)
        => Compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2") is NamedTypeSymbol definition
            ? (NamedTypeSymbol)definition.Construct(key, value) : null;

    BoundExpression DictionaryExpressionServices.ConvertCollection(BoundExpression expression, NamedTypeSymbol target,
        SyntaxNode syntax, bool inferred)
    {
        if (inferred)
        {
            if (IsAssignable(target, expression, out var inferredConversion))
                return ApplyConversion(expression, target, inferredConversion, syntax);
            ReportCollectionConversion(syntax, expression.Type!, target);
            return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
        }

        var conversion = Compilation.ClassifyConversion(expression.Type!, target);
        return conversion.Exists && conversion.IsImplicit
            ? ApplyConversion(expression, target, conversion, syntax) : expression;
    }

    BoundExpression DictionaryExpressionServices.InvalidDictionary(SyntaxNode syntax, string? destination)
    {
        if (destination is not null)
            ReportCannotConvertFromTypeToType("dictionary entry", destination, syntax.GetLocation());
        return ErrorExpression(reason: BoundExpressionReason.TypeMismatch);
    }

    BoundExpression DictionaryExpressionServices.BindPart(ExpressionSyntax syntax, TypeSymbol? target)
        => target is null or { TypeKind: TypeKind.Error } ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, target);

    BoundExpression DictionaryExpressionServices.ConvertPart(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target)
    {
        if (target.TypeKind == TypeKind.Error || expression.Type is not { TypeKind: not TypeKind.Error } source ||
            !ShouldAttemptConversion(expression))
            return expression;

        if (IsAssignable(target, source, out var conversion))
            return ApplyConversion(expression, target, conversion, syntax);

        ReportCollectionConversion(syntax, source, target);
        return expression;
    }

    void DictionaryExpressionServices.CheckSpread(ExpressionSyntax syntax, TypeSymbol source, TypeSymbol target)
    {
        if (!IsAssignable(target, source, out _))
            ReportCollectionConversion(syntax, source, target);
    }

    private void ReportCollectionConversion(SyntaxNode syntax, TypeSymbol source, TypeSymbol target)
        => ReportCannotConvertFromTypeToType(
            source.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            syntax.GetLocation());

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
            node => IsCheckedContext(RequiredSemanticModel.GetSyntax(node), defaultValue: true), out var value);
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

    private BoundExpression BindBooleanComprehensionCondition(ExpressionSyntax conditionSyntax)
    {
        var condition = BindExpression(conditionSyntax);
        if (condition.Type is not { TypeKind: not TypeKind.Error } source)
            return condition;

        var boolean = Compilation.GetSpecialType(SpecialType.System_Boolean);
        if (SymbolEqualityComparer.Default.Equals(source, boolean))
            return condition;
        if (IsAssignable(boolean, source, out var conversion))
            return ApplyConversion(condition, boolean, conversion, conditionSyntax);

        ReportCannotConvertFromTypeToType(
            source.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            boolean.ToDisplayStringForTypeMismatchDiagnostic(SymbolDisplayFormat.MinimallyQualifiedFormat),
            conditionSyntax.GetLocation());
        return condition;
    }

    protected virtual void OnComprehensionTargetBound(IdentifierNameSyntax syntax, LocalSymbol local)
    {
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
