using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : FunctionReturnServices
{
    BoundStatement FunctionReturnServices.AsStatement(BoundExpression expression) => ExpressionToStatement(expression);

    bool FunctionReturnServices.CanConvert(BoundExpression expression) => ShouldAttemptConversion(expression);

    BoundExpression FunctionReturnServices.ConvertTask(MethodSymbol method, BoundExpression expression, ExpressionSyntax syntax)
    {
        if (!TryConvertTaskLikeAsyncReturnExpression(method, expression, syntax, out var converted))
            Diagnostics.ReportAsyncTaskReturnCannotHaveExpression(
                method.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());

        return converted;
    }

    BoundExpression FunctionReturnServices.ConvertValue(TypeSymbol target, BoundExpression expression, ExpressionSyntax syntax)
    {
        if (IsAssignable(target, expression, out var conversion))
            return ApplyConversion(expression, target, conversion, syntax);

        ReportCannotConvertExpressionToType(expression, target, syntax.GetLocation());
        return expression;
    }

    BoundExpression FunctionReturnServices.ValidateReturn(MethodSymbol method, TypeSymbol target,
        BoundExpression expression, ExpressionSyntax syntax)
    {
        if (ReportStructUnionReturnMayBeDefault(target, expression, syntax))
            expression = new BoundErrorExpression(target, null, BoundExpressionReason.OtherError);

        return ValidateByRefReturnExpression(method, expression, syntax);
    }
}
