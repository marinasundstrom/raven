using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract BoundStatement BindMacroStatement(FreestandingMacroExpressionSyntax syntax);

    protected static bool IsImplicitReturnTarget(StatementSyntax statement)
    {
        var block = statement.Parent;
        if (block?.Parent is not (BaseMethodDeclarationSyntax or FunctionStatementSyntax or AccessorDeclarationSyntax or FunctionExpressionSyntax))
            return false;

        return block switch
        {
            BlockStatementSyntax body => body.Statements.Count > 0 && body.Statements[^1] == statement,
            BlockSyntax body => body.Statements.Count > 0 && body.Statements[^1] == statement,
            _ => false
        };
    }

    private TypeSymbol? GetImplicitReturnType(ExpressionStatementSyntax statement)
    {
        if (_containingSymbol is not MethodSymbol method || !IsImplicitReturnTarget(statement))
            return null;

        // A trailing expression can contain the first yield, before its arms have bound.
        MarkIteratorFromEnclosingSyntax(statement);
        return method.IsIterator ? null : GetReturnTargetType(method);
    }

    protected BoundStatement BindExpressionStatement(ExpressionStatementSyntax statement,
        TypeSymbol? contextualTargetType = null, bool preserveValue = false)
    {
        var syntax = statement.Expression;
        if (syntax is FreestandingMacroExpressionSyntax { TokenTree: not null } macro)
            return BindMacroStatement(macro);

        var returnType = GetImplicitReturnType(statement);

        // A trailing conditional in a discarded block only contributes side effects.
        if (!preserveValue && returnType is null && syntax is IfExpressionSyntax or IfPatternExpressionSyntax)
            return ExpressionToStatement(BindDiscardedBranchExpression(syntax));

        var target = contextualTargetType ?? returnType;
        // An earlier query may have bound a union case without its target.
        if (target is not null)
            RemoveCachedBoundNode(syntax);

        var expression = BindExpressionWithTargetType(syntax, target);
        var value = expression;
        while (value is BoundParenthesizedExpression parenthesized)
            value = parenthesized.Expression;

        if (value is BoundTypeExpression { TypeSymbol: not NullTypeSymbol } type)
        {
            _diagnostics.ReportTypeUsedAsValue(type.TypeSymbol.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            expression = new BoundErrorExpression(((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol, null, BoundExpressionReason.OtherError);
            CacheBoundNode(syntax, expression);
        }

        if (returnType is not null && ReportStructUnionReturnMayBeDefault(returnType, expression, syntax))
            expression = new BoundErrorExpression(returnType, null, BoundExpressionReason.OtherError);

        if (expression is BoundMethodGroupExpression group && group.GetConvertedType() is null)
        {
            expression = BindLocalMethodGroup(group, null, syntax);
            CacheBoundNode(syntax, expression);
        }

        return preserveValue ? new BoundExpressionStatement(expression) : ExpressionToStatement(expression);
    }

    protected BoundStatement ExpressionToStatement(BoundExpression expression)
    {
        return expression switch
        {
            BoundIfExpression ifExpr => new BoundIfStatement(
                ifExpr.Condition,
                ExpressionToStatement(ifExpr.ThenBranch),
                ifExpr.ElseBranch is not null ? ExpressionToStatement(ifExpr.ElseBranch) : null),
            BoundBlockExpression blockExpr => new BoundBlockStatement(blockExpr.Statements, blockExpr.LocalsToDispose),
            BoundAssignmentExpression assignmentExpr => new BoundAssignmentStatement(assignmentExpr),
            _ => new BoundExpressionStatement(expression),
        };
    }
}
