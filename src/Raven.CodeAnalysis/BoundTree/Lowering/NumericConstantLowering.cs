namespace Raven.CodeAnalysis;

internal static class NumericConstantLowering
{
    internal static BoundExpression Fold(BoundBinaryExpression expression)
    {
        // Binding diagnoses invalid constants. Only materialize successful evaluations.
        var status = BoundNumericConstantEvaluator.Evaluate(expression, IsChecked, out var value);
        return status == BoundNumericConstantEvaluator.Status.Constant
            ? new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, expression.Type!)
            : expression;
    }

    private static bool IsChecked(BoundExpression expression) => expression switch
    {
        BoundBinaryExpression binary => (binary.Operator.OperatorKind & BinaryOperatorKind.Checked) != 0,
        BoundUnaryExpression unary => unary.Operator.OperatorKind == BoundUnaryOperatorKind.CheckedUnaryMinus,
        BoundConversionExpression conversion => conversion.IsChecked,
        _ => false
    };
}
