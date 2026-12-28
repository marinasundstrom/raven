using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : BinaryExpressionServices
{
    Compilation BinaryExpressionServices.Compilation => Compilation;

    DiagnosticBag BinaryExpressionServices.Diagnostics => _diagnostics;

    bool BinaryExpressionServices.UnsafeEnabled => IsUnsafeEnabled;

    bool BinaryExpressionServices.HasErrors(BoundExpression expression) => HasExpressionErrors(expression);

    TypeSymbol? BinaryExpressionServices.Expected(InfixOperatorExpressionSyntax syntax) => GetScopedTargetType(syntax);

    BoundExpression BinaryExpressionServices.Operand(ExpressionSyntax syntax, TypeSymbol? target)
        => target is null ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, target);

    BoundExpression BinaryExpressionServices.Pipe(BoundExpression left, InfixOperatorExpressionSyntax syntax)
        => ApplyConditionalCallPolicy(new PipelineBinding(this, _diagnostics, syntax, left).Bind(), syntax);

    BoundExpression? BinaryExpressionServices.Concat(BoundExpression left, BoundExpression right, SyntaxNode? syntax)
        => ResolveBinaryStringMethod(left, right) is { } method
            ? CreateStringConcatInvocation(method, left, right, syntax)
            : null;

    bool BinaryExpressionServices.Constant(BoundExpression operand, ExpressionSyntax? syntax, out object? value)
        => syntax is null ? TryGetExpressionConstantValue(operand, out value) : TryEvaluateConstant(operand, syntax, out value);

    Conversion BinaryExpressionServices.StandardConversion(BoundExpression operand, TypeSymbol type)
        => BoundExpressionConversions.Classify(Compilation, operand, type, this, includeUserDefined: false);
}
