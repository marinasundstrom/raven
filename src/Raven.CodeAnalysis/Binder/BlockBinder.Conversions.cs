using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    protected bool IsAssignable(TypeSymbol targetType, BoundExpression sourceExpression, out Conversion conversion)
    {
        conversion = BoundExpressionConversions.Classify(Compilation, sourceExpression, targetType, this);
        return conversion.Exists && conversion.IsImplicit;
    }

    private bool TryClassifyParameterArgument(
        TypeSymbol parameterType,
        BoundExpression argument,
        out TypeSymbol targetType,
        out Conversion conversion)
    {
        if (IsAssignable(parameterType, argument, out conversion))
        {
            targetType = parameterType;
            return true;
        }

        if (parameterType is NullableTypeSymbol { UnderlyingType.IsValueType: false } nullableParameterType &&
            TryClassifyNullableReferenceUnderlyingArgument(nullableParameterType.UnderlyingType, argument.Type!, out conversion))
        {
            targetType = nullableParameterType.UnderlyingType;
            return true;
        }

        targetType = parameterType;
        return false;
    }

    private bool TryClassifyNullableReferenceUnderlyingArgument(
        TypeSymbol underlyingParameterType,
        TypeSymbol argumentType,
        out Conversion conversion)
    {
        if (IsAssignable(underlyingParameterType, argumentType, out conversion))
            return true;

        var plainArgumentType = argumentType.GetNonNullableType();
        if (SymbolEqualityComparer.Default.Equals(underlyingParameterType, plainArgumentType))
        {
            conversion = new Conversion(isImplicit: true, isIdentity: true);
            return true;
        }

        return false;
    }

    protected override BoundExpression BindLambdaToDelegateIfNeeded(BoundExpression expression, TypeSymbol targetType) =>
        expression is BoundFunctionExpression or BoundConversionExpression { Expression: BoundFunctionExpression, IsExplicit: false }
            ? Lambdas.Bind(expression, targetType)
            : expression;

    protected override BoundExpression ApplyConversion(BoundExpression expression, TypeSymbol targetType, Conversion conversion, SyntaxNode? syntax = null)
    {
        if (!conversion.Exists || expression is BoundErrorExpression)
            return expression;

        if (targetType.TypeKind == TypeKind.Error)
            return expression;

        if (RejectUnprovenRange(expression, targetType, conversion, syntax))
            return Compilation.BoundNodeFactory.ErrorExpression(targetType, reason: BoundExpressionReason.TypeMismatch);

        if (expression is BoundMethodGroupExpression methodGroup)
        {
            return ConvertMethodGroupToDelegate(methodGroup, targetType, syntax);
        }

        if (expression is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral } literal &&
            (!conversion.IsIdentity || !SymbolEqualityComparer.Default.Equals(literal.GetConvertedType(), targetType)))
        {
            return new BoundLiteralExpression(literal.Kind, literal.Value, literal.Type, targetType);
        }

        return conversion.IsIdentity ? expression : new BoundConversionExpression(expression, targetType, conversion);
    }

    protected override void ReportInvalidConversion(BoundExpression expression, TypeSymbol type, Location location)
        => ReportCannotConvertExpressionToType(expression, type, location);

    protected override bool ReportStructUnionReturnMayBeDefault(
        TypeSymbol returnType,
        BoundExpression expression,
        SyntaxNode? syntaxNode)
    {
        if (syntaxNode is null || returnType.TryGetUnion() is not { TypeKind: TypeKind.Struct })
            return false;

        if (expression.Type is { } expressionType &&
            expressionType.TypeKind != TypeKind.Error &&
            expressionType.TryGetUnion() is not { TypeKind: TypeKind.Struct })
        {
            return false;
        }

        if (!StructUnionDefaultStateFlow.ExpressionMayBeDefault(expression, syntaxNode, TryGetCachedBoundNode))
            return false;

        var unionType = returnType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        _diagnostics.ReportStructUnionReturnMayBeDefault(unionType, syntaxNode.GetLocation());
        return true;
    }
}
