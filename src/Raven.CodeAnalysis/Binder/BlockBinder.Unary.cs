using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : UnaryExpressionServices
{
    Binder UnaryExpressionServices.Scope => this;

    BoundExpression UnaryExpressionServices.Operand(ExpressionSyntax syntax, TypeSymbol? target) =>
        target is null ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, target);

    TypeSymbol? UnaryExpressionServices.Expected(PostfixOperatorExpressionSyntax syntax) => GetTargetType(syntax);

    BoundExpression? UnaryExpressionServices.InstanceMutation(BoundExpression operand, ExpressionSyntax syntax,
        SyntaxKind kind, bool returnInvocation) =>
        TryBindInstanceCompoundAssignment(operand, null, syntax, kind, returnInvocation);
}
