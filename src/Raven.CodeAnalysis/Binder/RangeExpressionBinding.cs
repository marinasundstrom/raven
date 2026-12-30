using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface RangeExpressionServices
{
    TypeSymbol IndexType { get; }
    TypeSymbol RangeType { get; }
    BoundExpression Operand(ExpressionSyntax syntax);
    BoundExpression ConvertOffset(BoundExpression value, ExpressionSyntax syntax);
}

internal static class RangeExpressionBinding
{
    internal static BoundExpression Index(RangeExpressionServices host, IndexExpressionSyntax syntax) =>
        BindIndex(host, syntax.Expression, fromEnd: true);

    internal static BoundExpression Range(RangeExpressionServices host, RangeExpressionSyntax syntax)
    {
        var start = syntax.LeftExpression is { } left ? BindIndex(host, left, fromEnd: false) : null;
        if (start is BoundErrorExpression)
            return start;

        var end = syntax.RightExpression is { } right ? BindIndex(host, right, fromEnd: false) : null;
        if (end is BoundErrorExpression)
            return end;

        return new BoundRangeExpression(start as BoundIndexExpression, end as BoundIndexExpression,
            host.RangeType, syntax.EqualsToken.Kind != SyntaxKind.EqualsToken);
    }

    private static BoundExpression BindIndex(RangeExpressionServices host, ExpressionSyntax syntax, bool fromEnd)
    {
        var value = host.Operand(syntax);
        // A ^ endpoint already bound its offset. An outer ^ still requires an integer.
        if (value is BoundErrorExpression || (!fromEnd && value is BoundIndexExpression))
            return value;

        var offset = host.ConvertOffset(value, syntax);
        return offset is BoundErrorExpression ? offset : new BoundIndexExpression(offset, fromEnd, host.IndexType);
    }
}
