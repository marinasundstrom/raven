using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CheckedBindingServices
{
    TypeSymbol ErrorType { get; }
    SyntaxNode? SyntaxFor(BoundExpression expression);
    TypeSymbol? Target(CheckedExpressionSyntax syntax);
    BoundExpression Operand(ExpressionSyntax syntax, TypeSymbol? target);
}

internal static class CheckedBinding
{
    // Lexical syntax supplies context without mutable binder state or cache keys.
    // An enclosing context never changes the body of a nested function.
    internal static bool IsCheckedContext(SyntaxNode? syntax, bool defaultValue = false)
    {
        for (var current = syntax; current is not null; current = current.Parent)
        {
            if (current is CheckedExpressionSyntax context)
                return context.Keyword.Kind == SyntaxKind.CheckedKeyword;
            if (current is CheckedStatementSyntax statement)
                return statement.Keyword.Kind == SyntaxKind.CheckedKeyword;
            if (current is FunctionExpressionSyntax or FunctionStatementSyntax or MemberDeclarationSyntax)
                return defaultValue;
        }
        return defaultValue;
    }

    internal static BoundExpression Bind(CheckedBindingServices host, CheckedExpressionSyntax syntax)
    {
        var operand = host.Operand(syntax.Expression, host.Target(syntax));
        return operand is BoundErrorExpression ? operand : new BoundParenthesizedExpression(operand);
    }

    internal static BoundBinaryOperator Binary(BoundBinaryOperator op, SyntaxNode? syntax) =>
        op.OperatorKind is BinaryOperatorKind.Addition or BinaryOperatorKind.Subtraction or BinaryOperatorKind.Multiplication &&
        op.LeftType.SpecialType is SpecialType.System_Int32 or SpecialType.System_UInt32 or
            SpecialType.System_Int64 or SpecialType.System_UInt64 or SpecialType.System_IntPtr or SpecialType.System_UIntPtr &&
        IsCheckedContext(syntax) ? op.WithChecked() : op;

    internal static BoundUnaryOperator Unary(BoundUnaryOperator op, SyntaxNode syntax) =>
        op.OperatorKind == BoundUnaryOperatorKind.UnaryMinus &&
        op.ResultType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64 &&
        IsCheckedContext(syntax) ? op.WithCheckedNegation() : op;

    private static bool Unsupported(BoundBinaryOperator op)
    {
        var kind = op.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
        return kind is BinaryOperatorKind.Addition or BinaryOperatorKind.Subtraction or BinaryOperatorKind.Multiplication &&
            ((op.OperatorKind & BinaryOperatorKind.Lifted) != 0 ||
             op.LeftType.TypeKind == TypeKind.Pointer || op.RightType.TypeKind == TypeKind.Pointer);
    }

    private static BoundNumericConstantEvaluator.Status Evaluate(CheckedBindingServices host,
        BoundExpression expression, SyntaxNode syntax, out object? value) =>
        BoundNumericConstantEvaluator.Evaluate(expression,
            node => IsCheckedContext(host.SyntaxFor(node) ?? syntax, defaultValue: true), out value);

    internal static bool TryEvaluateConstant(CheckedBindingServices host, BoundExpression expression,
        SyntaxNode syntax, out object? value)
    {
        var status = Evaluate(host, expression, syntax, out value);
        return status == BoundNumericConstantEvaluator.Status.Constant ||
            status == BoundNumericConstantEvaluator.Status.NotConstant && syntax is ExpressionSyntax source &&
            ConstantValueEvaluator.TryEvaluate(source, out value);
    }

    internal static BoundExpression Validate(CheckedBindingServices host, DiagnosticBag diagnostics,
        BoundExpression expression, SyntaxNode syntax)
    {
        if (expression is not (BoundBinaryExpression or BoundUnaryExpression or BoundConversionExpression))
            return expression;

        if (expression is BoundBinaryExpression binary && Unsupported(binary.Operator) && IsCheckedContext(syntax))
        {
            diagnostics.ReportCheckedExpressionOperationNotSupported("lifted or pointer arithmetic", syntax.GetLocation());
            return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.UnsupportedOperation);
        }

        switch (Evaluate(host, expression, syntax, out _))
        {
            case BoundNumericConstantEvaluator.Status.DivisionByZero:
                diagnostics.ReportConstantDivisionByZero(syntax.GetLocation());
                break;
            case BoundNumericConstantEvaluator.Status.Overflow:
                diagnostics.ReportConstantArithmeticOverflow(syntax.GetLocation());
                break;
            default:
                return expression;
        }
        return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.ConstantArithmeticError);
    }
}
