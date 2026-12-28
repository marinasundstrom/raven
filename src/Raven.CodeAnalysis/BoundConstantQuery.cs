using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class BoundConstantQuery
{
    internal static TypedConstant Create(BoundExpression expression)
    {
        if (expression is BoundConversionExpression conversion)
            expression = conversion.Expression;

        return expression switch
        {
            BoundLiteralExpression literal when literal.Kind == BoundLiteralExpressionKind.NullLiteral
                => TypedConstant.CreateNull(literal.GetConvertedType() ?? literal.Type),
            BoundLiteralExpression literal
                => TypedConstant.CreatePrimitive(literal.GetConvertedType() ?? literal.Type, literal.Value),
            BoundNameOfExpression name => TypedConstant.CreatePrimitive(name.StringType, name.Name),
            BoundFieldAccess fieldAccess when fieldAccess.Field is { IsConst: true } field
                => TypedConstant.CreatePrimitive(fieldAccess.Type, field.GetConstantValue()),
            _ => TypedConstant.CreateError(expression.Type)
        };
    }
}
