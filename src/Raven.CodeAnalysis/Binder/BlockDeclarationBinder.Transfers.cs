using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    private int _loopDepth;

    protected abstract TypeSymbol GetAbruptExpressionType(ExpressionSyntax expression);

    protected BoundStatement BindLoopBody(StatementSyntax syntax)
    {
        _loopDepth++;
        try
        {
            return BindStatement(syntax);
        }
        finally
        {
            _loopDepth--;
        }
    }

    private static bool IsMissingControlFlowLabel(SyntaxToken identifier)
        => identifier.IsMissing || identifier.Kind == SyntaxKind.None;

    private LabelSymbol? BindControlFlowLabel(SyntaxToken identifier, SyntaxNode transfer)
    {
        var symbol = LookupLabel(identifier, transfer, out var target);
        if (target is null)
            return null;

        var statement = target.Statement;
        while (statement is LabeledStatementSyntax labeled)
            statement = labeled.Statement;
        if (target.Span.Contains(transfer.Span) &&
            statement is WhileStatementSyntax or WhilePatternStatementSyntax or ForStatementSyntax or LoopStatementSyntax)
            return symbol;

        _diagnostics.ReportLabelDoesNotIdentifyEnclosingLoop(identifier.ValueText, identifier.GetLocation());
        return null;
    }

    protected BoundStatement BindBreakStatement(BreakStatementSyntax breakStatement)
    {
        var location = breakStatement.BreakKeyword.GetLocation();
        var targetLabel = BindControlFlowLabel(breakStatement.Identifier, breakStatement);

        if (_expressionContextDepth > 0)
        {
            _diagnostics.ReportBreakStatementInExpression(location);
        }
        else if (IsMissingControlFlowLabel(breakStatement.Identifier) && _loopDepth == 0)
        {
            _diagnostics.ReportBreakStatementNotWithinLoop(location);
        }

        return new BoundBreakStatement(targetLabel);
    }

    protected BoundStatement BindContinueStatement(ContinueStatementSyntax continueStatement)
    {
        var location = continueStatement.ContinueKeyword.GetLocation();
        var targetLabel = BindControlFlowLabel(continueStatement.Identifier, continueStatement);

        if (_expressionContextDepth > 0)
        {
            _diagnostics.ReportContinueStatementInExpression(location);
        }
        else if (IsMissingControlFlowLabel(continueStatement.Identifier) && _loopDepth == 0)
        {
            _diagnostics.ReportContinueStatementNotWithinLoop(location);
        }

        return new BoundContinueStatement(targetLabel);
    }

    protected BoundExpression BindBreakExpression(BreakExpressionSyntax breakExpression)
    {
        var targetLabel = BindControlFlowLabel(breakExpression.Identifier, breakExpression);
        if (IsMissingControlFlowLabel(breakExpression.Identifier) && _loopDepth == 0)
            _diagnostics.ReportBreakStatementNotWithinLoop(breakExpression.BreakKeyword.GetLocation());

        return new BoundBreakExpression(targetLabel, GetAbruptExpressionType(breakExpression));
    }

    protected BoundExpression BindContinueExpression(ContinueExpressionSyntax continueExpression)
    {
        var targetLabel = BindControlFlowLabel(continueExpression.Identifier, continueExpression);
        if (IsMissingControlFlowLabel(continueExpression.Identifier) && _loopDepth == 0)
            _diagnostics.ReportContinueStatementNotWithinLoop(continueExpression.ContinueKeyword.GetLocation());

        return new BoundContinueExpression(targetLabel, GetAbruptExpressionType(continueExpression));
    }

    protected BoundStatement BindGotoStatement(GotoStatementSyntax statement)
    {
        if (_expressionContextDepth > 0)
            _diagnostics.ReportGotoStatementInExpression(statement.GotoKeyword.GetLocation());

        var identifier = statement.Identifier;
        var label = LookupLabel(identifier, statement, out var target);
        if (target is null || label is null)
        {
            var name = identifier.IsMissing || SyntaxFacts.IsReservedWordKind(identifier.Kind) ? string.Empty : identifier.ValueText;
            return new BoundGotoStatement(CreateLabelSymbol(name, identifier.GetLocation(), statement));
        }

        if (DisposalServices.DisposalContract is { UseExceptionHandling: false })
        {
            if (DoesGotoSkipUseInitializer(statement, target))
                _diagnostics.Report(Targets.TargetDiagnostics.JumpSkipsResourceInitialization(identifier.GetLocation()));
        }
        else if (DoesGotoExitUseScope(statement, target))
        {
            _diagnostics.ReportGotoCannotExitUseScope(identifier.GetLocation());
        }
        SemanticModel?.RegisterGoto(statement, target);
        return new BoundGotoStatement(label, target.Span.Start < statement.Span.Start);
    }

    private static bool DoesGotoSkipUseInitializer(GotoStatementSyntax source, LabeledStatementSyntax target)
    {
        foreach (var scope in target.Ancestors())
        {
            if (IsLabelBoundary(scope))
                break;
            if (scope is not (BlockStatementSyntax or BlockSyntax or CompilationUnitSyntax))
                continue;
            if (scope.Parent is InBlockClauseSyntax && !scope.Span.Contains(source.Span))
                return true;
            foreach (var child in scope.ChildNodes())
            {
                var statement = child is GlobalStatementSyntax global ? global.Statement : child;
                if (statement.Span.Start >= target.Span.Start)
                    break;
                while (statement is LabeledStatementSyntax labeled)
                    statement = labeled.Statement;
                if (statement is UseDeclarationStatementSyntax { InBlockClause: null } use &&
                    source.Span.Start < use.Span.Start && use.Span.Start < target.Span.Start)
                    return true;
            }
        }
        return false;
    }

    private static bool DoesGotoExitUseScope(GotoStatementSyntax source, LabeledStatementSyntax target)
    {
        foreach (var scope in source.Ancestors())
        {
            if (IsLabelBoundary(scope))
                break;
            if (scope is not BlockStatementSyntax block)
                continue;
            if (block.Span.Contains(target.Span))
                break;
            if (block.Parent is InBlockClauseSyntax)
                return true;
            foreach (var child in block.Statements)
            {
                if (child.Span.Contains(source.Span))
                    break;
                var statement = child;
                while (statement is LabeledStatementSyntax labeled)
                    statement = labeled.Statement;
                if (statement is UseDeclarationStatementSyntax { InBlockClause: null })
                    return true;
            }
        }
        return false;
    }
}
