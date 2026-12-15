using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract bool HasUnreachableEndPoint(BlockStatementSyntax block);
    protected abstract BoundExpression BindPatternAssignment(PatternSyntax patternSyntax, BoundExpression right,
        SyntaxNode node, SyntaxKind declarationBindingKeywordKind = SyntaxKind.None);

    protected BoundStatement BindPatternDeclarationAssignmentStatement(PatternDeclarationAssignmentStatementSyntax syntax)
    {
        var keyword = syntax.BindingKeyword;
        if (!BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword.Kind))
        {
            _diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(keyword.GetLocation());
            var error = ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
            return new BoundExpressionStatement(new BoundErrorExpression(error, null, BoundExpressionReason.UnsupportedOperation));
        }

        CheckPatternBindingKeyword(keyword, syntax.Left);
        if (syntax.ElseClause is { } alternative)
            return BindLetElseStatement(syntax, alternative);

        var target = syntax.Left is VariablePatternSyntax { Designation: TypedVariableDesignationSyntax typed }
            ? BindTypeSyntaxAndReport(typed.TypeAnnotation.Type)
            : null;
        var right = BindExpressionWithTargetType(syntax.Right, target);
        var bound = BindPatternAssignment(syntax.Left, right, syntax, keyword.Kind);
        return bound is BoundAssignmentExpression assignment
            ? new BoundAssignmentStatement(assignment)
            : new BoundExpressionStatement(bound);
    }

    private BoundStatement BindLetElseStatement(PatternDeclarationAssignmentStatementSyntax syntax, ElseClauseSyntax alternative)
    {
        var input = BindExpression(syntax.Right);
        // Keep captures provisional until the failure branch has been bound.
        var scope = EnterBlockScope();
        BoundIsPatternExpression condition;
        try
        {
            condition = BindPatternTest(syntax.BindingKeyword, syntax.Left, input);
        }
        finally
        {
            ExitBlockScope(scope);
        }

        var failure = alternative.Statement;
        var body = BindStatement(failure);
        if (!IsEarlyExitStatement(failure) && !(failure is BlockStatementSyntax block && HasUnreachableEndPoint(block)))
            _diagnostics.ReportLetElseClauseMustNotCompleteNormally(alternative.GetLocation());

        RegisterConditionLocals(condition.Pattern);
        return new BoundIfStatement(condition, new BoundBlockStatement([]), body);
    }

    private static bool IsEarlyExitStatement(StatementSyntax statement)
    {
        return statement switch
        {
            ReturnStatementSyntax or
            MacroExpansionStatementSyntax { Keyword.ValueText: "expand" } or
            ExpressionStatementSyntax
            {
                Expression: MacroExpansionExpressionSyntax { Keyword.ValueText: "expand" }
            } or
            ThrowStatementSyntax or
            BreakStatementSyntax or
            ContinueStatementSyntax => true,
            BlockStatementSyntax block when block.Statements.Count > 0 => IsEarlyExitStatement(block.Statements[^1]),
            IfStatementSyntax { ElseClause: { } elseClause } ifStatement =>
                IsEarlyExitStatement(ifStatement.ThenStatement) &&
                IsEarlyExitStatement(elseClause.Statement),
            _ => false
        };
    }
}
