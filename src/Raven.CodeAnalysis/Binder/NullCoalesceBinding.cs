using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NullCoalesceServices : RightOperandServices
{
    BoundExpression BindFallback(ExpressionSyntax syntax, TypeSymbol target);
    bool HasUnreachableEndPoint(BlockSyntax block);
}

internal static class NullCoalesceBinding
{
    internal static BoundExpression Bind(NullCoalesceServices host, BoundExpression left, ExpressionSyntax fallback)
    {
        if (left is BoundErrorExpression)
            return left;

        var valueType = (left.Type ?? host.ErrorType).GetNonNullableType();
        var right = host.BindFallback(fallback, valueType);
        if (right is BoundErrorExpression)
            return right;

        // An abrupt fallback contributes no value to common-type inference.
        if (right is BoundReturnExpression or BoundThrowExpression or BoundBreakExpression or BoundContinueExpression ||
            fallback is BlockSyntax block && host.HasUnreachableEndPoint(block))
            return new BoundNullCoalesceExpression(left, right, valueType);

        var resultType = TypeSymbolNormalization.GetBestCommonType([valueType, right.Type ?? host.ErrorType]);
        var converted = host.Prepare(right, resultType, fallback);
        if (converted is BoundErrorExpression)
            return converted;

        // Preserve the nullable operand for the short-circuit test.
        return new BoundNullCoalesceExpression(left, converted, resultType);
    }
}
