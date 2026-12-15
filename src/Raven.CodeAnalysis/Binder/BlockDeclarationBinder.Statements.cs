using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    private int _unsafeBlockDepth;

    protected override bool IsInUnsafeContext => _unsafeBlockDepth > 0 || base.IsInUnsafeContext;

    protected abstract BoundStatement BindForStatement(ForStatementSyntax statement);
    protected abstract BoundStatement BindMatchStatement(MatchStatementSyntax statement);
    protected abstract BoundExpression BindAssignment(ExpressionSyntax leftSyntax, ExpressionSyntax rightSyntax,
        SyntaxNode node, SyntaxKind operatorTokenKind, BoundExpression? boundRight = null);

    public override BoundStatement BindStatement(StatementSyntax statement)
    {
        SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
        lock (_executionGate)
            return BindStatementCore(statement);
    }

    private BoundStatement BindStatementCore(StatementSyntax statement)
    {
        if (TryGetCachedBoundNode(statement) is BoundStatement cached)
        {
            RegisterCachedStatementDeclarations(statement, cached);
            return cached;
        }

        BoundStatement boundNode = statement switch
        {
            LocalDeclarationStatementSyntax localDeclaration => BindLocalDeclarationStatement(localDeclaration),
            UseDeclarationStatementSyntax useDeclaration => BindUseDeclarationStatement(useDeclaration),
            AssignmentStatementSyntax assignmentStatement => BindAssignmentStatement(assignmentStatement),
            PatternDeclarationAssignmentStatementSyntax patternDeclarationAssignment => BindPatternDeclarationAssignmentStatement(patternDeclarationAssignment),
            MatchStatementSyntax matchStatement => BindMatchStatement(matchStatement),
            ExpressionStatementSyntax expressionStmt => BindExpressionStatement(expressionStmt),
            IfStatementSyntax ifStmt => BindIfStatement(ifStmt),
            IfPatternStatementSyntax ifPatternStmt => BindIfPatternStatement(ifPatternStmt),
            WhileStatementSyntax whileStmt => BindWhileStatement(whileStmt),
            WhilePatternStatementSyntax whilePatternStmt => BindWhilePatternStatement(whilePatternStmt),
            LoopStatementSyntax loopStmt => BindLoopStatement(loopStmt),
            LockStatementSyntax lockStmt => BindLockStatement(lockStmt),
            TryStatementSyntax tryStmt => BindTryStatement(tryStmt),
            FunctionStatementSyntax function => BindFunction(function),
            TypeDeclarationStatementSyntax typeDeclarationStatement => BindTypeDeclarationStatement(typeDeclarationStatement),
            ReturnStatementSyntax returnStatement => BindReturnStatement(returnStatement),
            ThrowStatementSyntax throwStatement => BindThrowStatement(throwStatement),
            BlockStatementSyntax blockStmt => BindBlockStatement(blockStmt),
            CheckedStatementSyntax checkedStatement => BindBlockStatement(checkedStatement.Block),
            UnsafeStatementSyntax unsafeStatement => BindUnsafeStatement(unsafeStatement),
            ForStatementSyntax forStmt => BindForStatement(forStmt),
            LabeledStatementSyntax labeledStatement => BindLabeledStatement(labeledStatement),
            GotoStatementSyntax gotoStatement => BindGotoStatement(gotoStatement),
            BreakStatementSyntax breakStatement => BindBreakStatement(breakStatement),
            ContinueStatementSyntax continueStatement => BindContinueStatement(continueStatement),
            YieldStatementSyntax yieldStatement => BindYieldStatement(yieldStatement),
            EmptyStatementSyntax => UnitStatement(),
            IncompleteStatementSyntax => new BoundExpressionStatement(new BoundErrorExpression(((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol, reason: BoundExpressionReason.OtherError)),
            _ => throw new NotSupportedException($"Unsupported statement: {statement.Kind}")
        };

        CacheBoundNode(statement, boundNode);

        return boundNode;
    }

    private void RegisterCachedStatementDeclarations(StatementSyntax syntax, BoundStatement statement)
    {
        switch (statement)
        {
            case BoundLocalDeclarationStatement:
            case BoundBlockStatement when syntax is LocalDeclarationStatementSyntax or UseDeclarationStatementSyntax { InBlockClause: null }:
                RegisterCachedLocals(statement);
                break;

            case BoundIfStatement { Condition: BoundIsPatternExpression condition }
                when syntax is PatternDeclarationAssignmentStatementSyntax { ElseClause: not null }:
                RegisterConditionLocals(condition.Pattern);
                break;

            case BoundAssignmentStatement { Expression: BoundPatternAssignmentExpression patternAssignment }:
                RegisterConditionLocals(patternAssignment.Pattern);
                break;
        }
    }

    private BoundStatement BindTypeDeclarationStatement(TypeDeclarationStatementSyntax statement)
    {
        ResolveLocalType(statement);
        return UnitStatement();
    }

    private BoundExpressionStatement UnitStatement()
        => new(new BoundUnitExpression(BindingRuntime.GetSpecialType(SpecialType.System_Unit)));

    private BoundStatement BindUnsafeStatement(UnsafeStatementSyntax unsafeStatement)
    {
        _unsafeBlockDepth++;
        try
        {
            return BindBlockStatement(unsafeStatement.Block);
        }
        finally
        {
            _unsafeBlockDepth--;
        }
    }

    protected BoundExpression BindUnsafeExpression(UnsafeExpressionSyntax unsafeExpression, bool allowReturn)
    {
        _unsafeBlockDepth++;
        try
        {
            return BindBlock(unsafeExpression.Block, allowReturn: allowReturn);
        }
        finally
        {
            _unsafeBlockDepth--;
        }
    }

    protected BoundExpression BindAssignmentExpression(AssignmentExpressionSyntax syntax)
    {
        return BindAssignment(syntax.Left, syntax.Right, syntax, syntax.OperatorToken.Kind);
    }

    private BoundStatement BindAssignmentStatement(AssignmentStatementSyntax syntax)
    {
        var bound = BindAssignment(syntax.Left, syntax.Right, syntax, syntax.OperatorToken.Kind);
        if (bound is BoundAssignmentExpression assignment)
            return new BoundAssignmentStatement(assignment);

        return new BoundExpressionStatement(bound);
    }

    private BoundExpression BindAssignment(ExpressionOrPatternSyntax leftSyntax, ExpressionSyntax rightSyntax, SyntaxNode node, SyntaxKind operatorTokenKind)
    {
        if (leftSyntax is ExpressionSyntax leftExpression)
            return BindAssignment(leftExpression, rightSyntax, node, operatorTokenKind);

        var right = BindExpression(rightSyntax);
        if (leftSyntax is PatternSyntax patternSyntax)
        {
            if (operatorTokenKind != SyntaxKind.EqualsToken)
            {
                _diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
                return new BoundErrorExpression(((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol, reason: BoundExpressionReason.UnsupportedOperation);
            }

            return BindPatternAssignment(patternSyntax, right, node);
        }

        _diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
        return new BoundErrorExpression(right.Type ?? ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol, reason: BoundExpressionReason.NotFound);
    }
}
