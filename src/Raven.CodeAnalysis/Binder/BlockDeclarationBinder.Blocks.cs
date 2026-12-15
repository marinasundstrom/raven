using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract void ReportUnreachableStatements(SyntaxNode block);
    protected abstract TypeSymbol? GetScopedTargetType(SyntaxNode node);
    protected abstract BoundStatement BindExpressionStatement(ExpressionStatementSyntax expressionStmt,
        TypeSymbol? contextualTargetType = null, bool preserveValue = false);

    protected BoundStatement BindUseDeclarationStatement(UseDeclarationStatementSyntax statement)
        => statement.InBlockClause is { } clause
            ? BindStatementBlock(clause.Block, statement)
            : BindUseDeclarationCore(statement.Declaration);

    public virtual BoundBlockStatement BindBlockStatement(BlockStatementSyntax block)
        => TryGetCachedBoundNode(block) as BoundBlockStatement ?? BindStatementBlock(block, null);

    private BoundBlockStatement BindStatementBlock(BlockStatementSyntax block, UseDeclarationStatementSyntax? resource)
    {
        SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
        var scope = EnterBlockScope();
        try
        {
            var statements = block.Statements;
            var bound = ImmutableArray.CreateBuilder<BoundStatement>(statements.Count + (resource is null ? 0 : 1));
            if (resource is not null)
                bound.Add(BindUseDeclarationCore(resource.Declaration));

            PrepareBlock(scope, block, statements);
            foreach (var statement in statements)
            {
                SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
                bound.Add(BindStatement(statement));
            }

            var result = new BoundBlockStatement(bound.MoveToImmutable(), BlockResources(scope));
            // BindStatement caches the entire use statement, including its resource.
            if (resource is null)
            {
                CacheBoundNode(block, result);
                SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
                ReportUnreachableStatements(block);
            }
            return result;
        }
        finally
        {
            ExitBlockScope(scope);
        }
    }

    public virtual BoundBlockExpression BindBlock(BlockSyntax block, bool allowReturn = true, bool isExpressionContext = true)
    {
        var target = GetScopedTargetType(block);
        var cached = target is null ? TryGetCachedBoundNode(block) : TryGetCachedBoundNode(block, target);
        if (cached is BoundBlockExpression existing)
            return existing;

        SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
        var scope = EnterBlockScope();
        if (isExpressionContext)
            _expressionContextDepth++;
        try
        {
            var statements = block.Statements;
            PrepareBlock(scope, block, statements);
            var unit = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
            var bound = ImmutableArray.CreateBuilder<BoundStatement>(statements.Count);
            var disallowedReturn = false;
            for (var i = 0; i < statements.Count; i++)
            {
                SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
                var statement = statements[i];
                if (!allowReturn && statement is ReturnStatementSyntax ret)
                {
                    disallowedReturn = true;
                    _diagnostics.ReportReturnStatementInExpression(statement.GetLocation());
                    bound.Add(new BoundExpressionStatement(ret.Expression is { } expr ? BindExpression(expr) : new BoundUnitExpression(unit)));
                }
                else if (isExpressionContext && i == statements.Count - 1 && statement is ExpressionStatementSyntax last)
                {
                    var value = BindExpressionStatement(last, target, preserveValue: true);
                    CacheBoundNode(last, value);
                    bound.Add(value);
                }
                else
                {
                    var item = BindStatement(statement);
                    if (!allowReturn && item is BoundReturnStatement returned)
                    {
                        disallowedReturn = true;
                        _diagnostics.ReportReturnStatementInExpression(statement.GetLocation());
                        item = new BoundExpressionStatement(returned.Expression ?? new BoundUnitExpression(unit));
                    }
                    bound.Add(item);
                }
            }

            var result = new BoundBlockExpression(bound.MoveToImmutable(), unit, BlockResources(scope));
            if (target is null)
                CacheBoundNode(block, result);
            else
                CacheBoundNode(block, result, target);

            if (!disallowedReturn)
            {
                SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
                ReportUnreachableStatements(block);
            }
            return result;
        }
        finally
        {
            ExitBlockScope(scope);
            if (isExpressionContext)
                _expressionContextDepth--;
        }
    }
}
