namespace Raven.CodeAnalysis;

internal sealed partial class BoundReturnStatement(
    BoundExpression? expression,
    Raven.CodeAnalysis.Syntax.ExpressionSyntax? expressionSyntax = null) : BoundStatement
{
    public BoundExpression? Expression { get; } = expression;

    public Syntax.ExpressionSyntax? ExpressionSyntax { get; } = expressionSyntax;
}
