using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract BlockDeclarationBinder GetBranchBinder(SyntaxNode syntax);

    protected BoundExpression BindDiscardedBranchExpression(ExpressionSyntax syntax)
    {
        var expression = syntax switch
        {
            IfExpressionSyntax test => BindDiscardedConditional(test, test.Expression, test.ElseClause),
            IfPatternExpressionSyntax test => BindDiscardedConditional(test, test.Expression, test.ElseClause),
            BlockSyntax block => BindBlock(block, allowReturn: true, isExpressionContext: false),
            _ => BindExpressionWithTargetType(syntax, null)
        };

        // Semantic queries need the original value, before the enclosing branch discards it.
        CacheBoundNode(syntax, expression);
        if (expression.Type?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void ||
            BoundNodeFacts.IsAbruptExpression(expression))
            return expression;

        var unit = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
        return new BoundBlockExpression(
            [ExpressionToStatement(expression), new BoundExpressionStatement(new BoundUnitExpression(unit))], unit);
    }

    private BoundExpression BindDiscardedConditional(ExpressionSyntax syntax, ExpressionSyntax body, ElseExpressionClauseSyntax? alternative)
    {
        // Pattern binding can introduce locals before the condition has finished binding.
        var scope = syntax is IfPatternExpressionSyntax or IfExpressionSyntax { Condition: IsPatternExpressionSyntax }
            ? EnterBlockScope() : null;
        BoundExpression condition;
        BoundExpression thenBranch;
        try
        {
            condition = syntax is IfExpressionSyntax test
                ? BindBooleanCondition(BindExpression(test.Condition), test.Condition)
                : BindIfPatternCondition((IfPatternExpressionSyntax)syntax);
            if (condition is BoundIsPatternExpression pattern)
                RegisterConditionLocals(pattern.Pattern);
            thenBranch = GetBranchBinder(syntax).BindDiscardedBranchExpression(body);
        }
        finally
        {
            if (scope is not null)
                ExitBlockScope(scope);
        }

        var elseBranch = alternative is null ? null : GetBranchBinder(alternative).BindDiscardedBranchExpression(alternative.Expression);
        return new BoundIfExpression(condition, thenBranch, elseBranch);
    }
}
