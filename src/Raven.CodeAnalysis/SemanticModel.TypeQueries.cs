using System.Diagnostics.CodeAnalysis;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    /// <summary>
    /// Gets type information about an expression.
    /// </summary>
    /// <param name="expr">The expression syntax node</param>
    /// <returns>The type info</returns>
    public TypeInfo GetTypeInfo(ExpressionSyntax expr)
    {
        ValidateSyntaxNode(expr, nameof(expr));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        using var semanticQueryBinding = EnterSemanticQueryBinding();
        Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoQuery();

        if (expr is FreestandingMacroExpressionSyntax invocation &&
            GetMacroExpansion(invocation)?.Statement is not null)
            return new TypeInfo(null, null);

        EnsureContainingFreestandingMacroReplacementSyntax(expr);
        if (TryGetMacroReplacementSyntax(expr, out var macroReplacement) &&
            macroReplacement is ExpressionSyntax replacementExpression &&
            !ReferenceEquals(replacementExpression, expr))
        {
            return CacheQueryTypeInfo(expr, GetTypeInfo(replacementExpression));
        }

        if (Compilation.Options.EnableIsNotNullNarrowing &&
            GetBoundNode(expr) is BoundExpression
            {
                Type: { } narrowedType
            } narrowedExpression &&
            narrowedExpression is BoundNullableValueExpression or
                BoundConversionExpression { IsNullableSuppression: true })
        {
            return CacheExpressionTypeInfo(expr, AvailableIdentity(narrowedType));
        }

        if (expr is PostfixOperatorExpressionSyntax
            {
                Kind: SyntaxKind.SuppressNullableWarningExpression,
                Expression: LiteralExpressionSyntax { Kind: SyntaxKind.NullLiteralExpression }
            } &&
            TryBindInterestRegion(expr, out var suppressedNullExpression) &&
            suppressedNullExpression is BoundConversionExpression { IsNullableSuppression: true, Type: { } suppressedType })
        {
            // Argument pre-inference can cache a targetless null before the
            // enclosing assignment or invocation supplies its reference target.
            return CacheExpressionTypeInfo(expr, AvailableIdentity(suppressedType));
        }

        if (TryGetAvailableTypeInfo(expr, out var availableTypeInfo))
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoSymbolHit();
            return CacheExpressionTypeInfo(expr, availableTypeInfo);
        }

        if (expr is FunctionExpressionSyntax functionExpression &&
            TryGetFunctionExpressionDelegateType(functionExpression, out var functionDelegateType) &&
            functionDelegateType is not null &&
            functionDelegateType.TypeKind != TypeKind.Error)
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoSymbolHit();
            return CacheExpressionTypeInfo(expr, AvailableIdentity(functionDelegateType));
        }

        if (TryGetNodeInterestSymbolType(expr, out var nodeInterestType) &&
            nodeInterestType is not null &&
            nodeInterestType.TypeKind != TypeKind.Error)
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoSymbolHit();
            return CacheExpressionTypeInfo(expr, AvailableIdentity(nodeInterestType));
        }

        if (expr is DefaultExpressionSyntax { Type: null } &&
            TryGetTargetTypeForExpression(expr, out var defaultTargetType) &&
            defaultTargetType is not null &&
            defaultTargetType.TypeKind != TypeKind.Error)
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoSymbolHit();
            var defaultValueType = defaultTargetType.GetDefaultValueType();
            return CacheExpressionTypeInfo(expr, AvailableIdentity(defaultValueType));
        }

        var symbolInfo = GetSymbolInfo(expr);
        var symbolType = GetTypeFromSymbol(symbolInfo.Symbol);
        if (symbolType is null && symbolInfo.Symbol is not null)
        {
            EnsureDeclarationInterestBound(symbolInfo.Symbol);
            symbolType = GetTypeFromSymbol(symbolInfo.Symbol);
        }
        if (symbolType is not null && symbolType.TypeKind != TypeKind.Error)
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoSymbolHit();
            return CacheExpressionTypeInfo(expr, AvailableIdentity(symbolType));
        }

        Compilation.PerformanceInstrumentation.SemanticQuery.RecordTypeInfoBoundFallback();
        var boundExpr = GetBoundNode(expr) as BoundExpression;
        var naturalType = boundExpr?.Type;
        var convertedType = boundExpr?.GetConvertedType() ?? naturalType;
        if (convertedType is null && TryBindInterestRegion(expr, out var region))
        {
            boundExpr = region;
            naturalType = region.Type;
            convertedType = region.GetConvertedType() ?? naturalType;
        }

        if (boundExpr is null)
            return new TypeInfo(null, null);

        if (TryGetContextualConvertedType(expr, naturalType, out var contextualConvertedType))
            convertedType = contextualConvertedType;

        var conversion = boundExpr switch
        {
            BoundConversionExpression cast => cast.Conversion,
            BoundAsExpression asExpression => asExpression.Conversion,
            _ => ComputeConversion(naturalType, convertedType)
        };

        return CacheQueryTypeInfo(expr, new TypeInfo(naturalType, convertedType, conversion));
    }

    private TypeInfo CacheExpressionTypeInfo(ExpressionSyntax expression, TypeInfo info)
    {
        if (TryGetContextualConvertedType(expression, info.Type, out var contextual) &&
            !SymbolEqualityComparer.Default.Equals(info.ConvertedType, contextual))
        {
            info = new TypeInfo(info.Type, contextual, ComputeConversion(info.Type, contextual));
        }

        return CacheQueryTypeInfo(expression, info);
    }

    private TypeInfo CacheQueryTypeInfo(SyntaxNode node, TypeInfo info)
    {
        if (HasTypeInfo(info))
            StoreTypeMapping(node, info);
        return info;
    }

    public bool TryGetTypeInfo(ExpressionSyntax expression, out TypeInfo typeInfo)
    {
        typeInfo = GetTypeInfo(expression);
        return HasTypeInfo(typeInfo);
    }

    private bool TryGetNodeInterestSymbolType(ExpressionSyntax expression, out TypeSymbol? type)
    {
        if (TryLookupVisibleValueSymbol(expression) is { } visibleSymbol)
        {
            type = GetTypeFromSymbol(visibleSymbol);
            if (type is not null)
                return true;
        }

        if (TryGetNodeInterestSymbolInfo(expression, out var symbolInfo))
        {
            type = GetTypeFromSymbol(symbolInfo.Symbol);
            return type is not null;
        }

        type = null;
        return false;
    }

    internal TypedConstant GetConstantValue(ExpressionSyntax expression)
    {
        ValidateSyntaxNode(expression, nameof(expression));

        if (ConstantValueEvaluator.TryEvaluate(expression, out var value))
        {
            var typeInfo = GetTypeInfo(expression);
            return TypedConstant.CreatePrimitive(typeInfo.ConvertedType ?? typeInfo.Type, value);
        }

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        using var semanticQueryBinding = EnterSemanticQueryBinding();
        if (!TryGetBoundNodeForSemanticQuery(expression, out var boundNode) ||
            boundNode is not BoundExpression boundExpression)
            return TypedConstant.CreateError(null);

        return CreateTypedConstantCore(boundExpression);
    }

    /// <summary>
    /// Gets type information about a type syntax.
    /// </summary>
    /// <param name="typeSyntax">The type syntax node.</param>
    public TypeInfo GetTypeInfo(TypeSyntax typeSyntax)
    {
        ValidateSyntaxNode(typeSyntax, nameof(typeSyntax));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        if (typeSyntax is ExpressionSyntax expressionSyntax &&
            !IsExplicitTypeSyntaxContext(typeSyntax))
        {
            return GetTypeInfo(expressionSyntax);
        }

        if (TryGetCachedTypeInfo(typeSyntax, out var cached) && HasNonErrorTypeInfo(cached))
            return cached;

        if (GetAvailablePredefinedTypeInfo(typeSyntax) is { } predefined)
            return CacheQueryTypeInfo(typeSyntax, predefined);

        Compilation.EnsureSourceDeclarationsDeclared();
        if (TryGetAvailableTypeInfo(typeSyntax, out var available))
            return available;

        if (TryGetTypeFromOwningDeclaration(typeSyntax, out var declaredType))
            return CacheQueryTypeInfo(typeSyntax, AvailableIdentity(declaredType));

        var binder = GetBinder(typeSyntax);
        try
        {
            var result = binder.BindTypeSyntax(typeSyntax);
            var type = result.Success
                ? result.ResolvedType
                : null;

            if (type is null || type.TypeKind == TypeKind.Error)
                return new TypeInfo(null, null);

            return CacheQueryTypeInfo(typeSyntax, AvailableIdentity(type));
        }
        catch
        {
            return new TypeInfo(null, null);
        }
    }

    private bool TryGetTypeFromOwningDeclaration(TypeSyntax typeSyntax, [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        if (typeSyntax.Parent is not TypeAnnotationClauseSyntax annotation)
            return false;

        type = annotation.Parent switch
        {
            PropertyDeclarationSyntax propertyDeclaration when GetDeclaredSymbol(propertyDeclaration) is PropertySymbol property
                => property.Type,
            EventDeclarationSyntax eventDeclaration when GetDeclaredSymbol(eventDeclaration) is EventSymbol @event
                => @event.Type,
            IndexerDeclarationSyntax indexerDeclaration when GetDeclaredSymbol(indexerDeclaration) is PropertySymbol indexer
                => indexer.Type,
            ParameterSyntax parameterSyntax when GetDeclaredSymbol(parameterSyntax) is ParameterSymbol parameter
                => parameter.Type,
            _ => null
        };

        return type is not null && type.TypeKind != TypeKind.Error;
    }

    public bool TryGetTypeInfo(TypeSyntax typeSyntax, out TypeInfo typeInfo)
    {
        typeInfo = GetTypeInfo(typeSyntax);
        return HasTypeInfo(typeInfo);
    }

    private static TypedConstant CreateTypedConstantCore(BoundExpression expression)
    {
        if (expression is BoundConversionExpression conversion)
            expression = conversion.Expression;

        return expression switch
        {
            BoundLiteralExpression literal when literal.Kind == BoundLiteralExpressionKind.NullLiteral
                => TypedConstant.CreateNull(literal.GetConvertedType() ?? literal.Type),
            BoundLiteralExpression literal
                => TypedConstant.CreatePrimitive(literal.GetConvertedType() ?? literal.Type, literal.Value),
            BoundFieldAccess fieldAccess when fieldAccess.Field is { IsConst: true } field
                => TypedConstant.CreatePrimitive(fieldAccess.Type, field.GetConstantValue()),
            _ => TypedConstant.CreateError(expression.Type)
        };
    }
}
