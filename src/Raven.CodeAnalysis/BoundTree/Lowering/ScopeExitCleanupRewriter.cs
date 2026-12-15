using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal interface ScopeExitServices
{
    LocalSymbol CreateTemporary(string name, TypeSymbol type);
    LabelSymbol CreateSkipLabel();
    BoundStatement? LowerCleanup(BoundVariableDeclarator resource);
}

internal sealed class ScopeExitCleanupRewriter(ScopeExitServices owner) : BoundTreeRewriter
{
    internal static BoundNode Rewrite(ScopeExitServices owner, BoundNode body)
    {
        var rewriter = new ScopeExitCleanupRewriter(owner);
        rewriter.Visit(body); // Index destination lifetimes, including forward labels.
        if (rewriter._handled.Count == 0)
            return body;
        rewriter._indexing = false;
        return rewriter.Visit(body)!;
    }

    private bool _indexing = true;
    private readonly List<BoundVariableDeclarator> _active = new();
    private readonly Dictionary<LabelSymbol, ImmutableArray<BoundVariableDeclarator>> _labels = new(SymbolEqualityComparer.Default);
    private readonly HashSet<LocalSymbol> _handled = new(SymbolEqualityComparer.Default);
    private readonly Stack<int> _loops = new();

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;

    private ImmutableArray<LocalSymbol> Remaining(ImmutableArray<LocalSymbol> locals)
    {
        if (locals.IsEmpty)
            return locals;

        var remaining = ImmutableArray.CreateBuilder<LocalSymbol>(locals.Length);
        foreach (var local in locals)
        {
            if (!_handled.Contains(local))
                remaining.Add(local);
        }

        return remaining.ToImmutable();
    }

    private void AppendCleanup(List<BoundStatement> statements, int depth)
    {
        for (var i = _active.Count - 1; i >= depth; i--)
        {
            if (owner.LowerCleanup(_active[i]) is { } cleanup)
                statements.Add(cleanup);
        }
    }

    private void IndexBlock(IEnumerable<BoundStatement> statements, int depth)
    {
        foreach (var statement in statements)
            VisitStatement(statement);
        _active.RemoveRange(depth, _active.Count - depth);
    }

    private List<BoundStatement> RewriteStatements(IEnumerable<BoundStatement> items)
    {
        var statements = new List<BoundStatement>();
        foreach (var item in items)
            statements.Add(VisitStatement(item));
        return statements;
    }

    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        var depth = _active.Count;
        if (_indexing)
        {
            IndexBlock(node.Statements, depth);
            return node;
        }
        var statements = RewriteStatements(node.Statements);
        AppendCleanup(statements, depth);
        _active.RemoveRange(depth, _active.Count - depth);
        return new BoundBlockStatement(statements, Remaining(node.LocalsToDispose), node.IntroduceILScope);
    }

    public override BoundNode? VisitBlockExpression(BoundBlockExpression node)
    {
        var depth = _active.Count;
        if (_indexing)
        {
            IndexBlock(node.Statements, depth);
            return node;
        }
        var statements = RewriteStatements(node.Statements);
        if (_active.Count > depth)
        {
            // A value block computes its result while resources are still alive.
            BoundExpression? result = null;
            if (statements.LastOrDefault() is BoundExpressionStatement tail &&
                tail.Expression.Type is { } resultType && resultType.SpecialType != SpecialType.System_Void)
            {
                var temporary = owner.CreateTemporary("useResult", resultType);
                statements[^1] = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(temporary, tail.Expression)]);
                result = new BoundLocalAccess(temporary);
            }
            AppendCleanup(statements, depth);
            if (result is not null)
                statements.Add(new BoundExpressionStatement(result));
        }
        _active.RemoveRange(depth, _active.Count - depth);
        return new BoundBlockExpression(statements, node.UnitType, Remaining(node.LocalsToDispose), node.IntroduceILScope);
    }

    public override BoundNode? VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
    {
        if (!node.IsUsing)
            return base.VisitLocalDeclarationStatement(node);

        var statements = _indexing ? null : new List<BoundStatement>();
        foreach (var declarator in node.Declarators)
        {
            // Initializer exits must not dispose this resource yet.
            var initialized = (BoundVariableDeclarator)VisitVariableDeclarator(declarator)!;
            statements?.Add(new BoundLocalDeclarationStatement([initialized]));
            _active.Add(declarator);
            if (_indexing)
                _handled.Add(declarator.Local);
        }
        return statements is null ? node : new BoundBlockStatement(statements);
    }

    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
    {
        if (_indexing)
            _labels[node.Label] = _active.ToImmutableArray();
        return base.VisitLabeledStatement(node);
    }

    private int RetainedDepth(LabelSymbol target)
    {
        if (_indexing || !_labels.TryGetValue(target, out var destination))
            return 0;

        // Both passes track the original declarators. Shared lifetimes form a prefix.
        var depth = 0;
        while (depth < _active.Count && depth < destination.Length &&
            ReferenceEquals(_active[depth], destination[depth]))
            depth++;
        return depth;
    }

    private BoundStatement Transfer(BoundStatement transfer, int depth)
    {
        if (_indexing || depth == _active.Count)
            return transfer;
        var cleanup = new List<BoundStatement>();
        AppendCleanup(cleanup, depth);
        if (cleanup.Count == 0)
            return transfer;
        cleanup.Add(transfer);
        return new BoundBlockStatement(cleanup);
    }

    public override BoundNode? VisitGotoStatement(BoundGotoStatement node)
        => Transfer(node, RetainedDepth(node.Target));

    public override BoundNode? VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
    {
        var condition = (BoundExpression)VisitExpression(node.Condition)!;
        if (_indexing)
            return node;
        var cleanup = new List<BoundStatement>();
        AppendCleanup(cleanup, RetainedDepth(node.Target));
        if (cleanup.Count == 0)
            return new BoundConditionalGotoStatement(node.Target, condition, node.JumpIfTrue);
        var skip = owner.CreateSkipLabel();
        cleanup.Insert(0, new BoundConditionalGotoStatement(skip, condition, !node.JumpIfTrue));
        cleanup.Add(new BoundGotoStatement(node.Target));
        cleanup.Add(new BoundLabeledStatement(skip, new BoundBlockStatement([])));
        return new BoundBlockStatement(cleanup);
    }

    public override BoundNode? VisitReturnStatement(BoundReturnStatement node)
    {
        var expression = (BoundExpression?)VisitExpression(node.Expression);
        if (_indexing || _active.Count == 0)
            return node.Update(expression, node.ExpressionSyntax);
        var statements = new List<BoundStatement>();
        if (expression is not null)
        {
            if (expression.Type is not { } returnType || returnType.SpecialType == SpecialType.System_Void)
            {
                statements.Add(new BoundExpressionStatement(expression));
                expression = null;
            }
            else
            {
                var temporary = owner.CreateTemporary("useReturn", returnType);
                statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(temporary, expression)]));
                expression = new BoundLocalAccess(temporary);
            }
        }
        AppendCleanup(statements, 0);
        statements.Add(node.Update(expression, node.ExpressionSyntax));
        return new BoundBlockStatement(statements);
    }

    public override BoundNode? VisitReturnExpression(BoundReturnExpression node)
    {
        var returned = (BoundStatement)VisitReturnStatement(new BoundReturnStatement(node.Expression))!;
        return returned is BoundReturnStatement simple
            ? node.Update(simple.Expression, node.Type!)
            : new BoundBlockExpression([returned], node.Type!);
    }

    // For-loops may remain structured until a backend selects its iteration plan.
    public override BoundNode? VisitForStatement(BoundForStatement node)
    {
        _loops.Push(_active.Count);
        try { return base.VisitForStatement(node); }
        finally { _loops.Pop(); }
    }

    private int LoopDepth(LabelSymbol? target)
        => target is not null ? RetainedDepth(target) : _loops.Peek();

    public override BoundNode? VisitBreakStatement(BoundBreakStatement node)
        => Transfer(node, LoopDepth(node.TargetLabel));

    public override BoundNode? VisitContinueStatement(BoundContinueStatement node)
        => Transfer(node, LoopDepth(node.TargetLabel));

    public override BoundNode? VisitBreakExpression(BoundBreakExpression node)
        => new BoundBlockExpression([Transfer(new BoundBreakStatement(node.TargetLabel), LoopDepth(node.TargetLabel))], node.Type!);

    public override BoundNode? VisitContinueExpression(BoundContinueExpression node)
        => new BoundBlockExpression([Transfer(new BoundContinueStatement(node.TargetLabel), LoopDepth(node.TargetLabel))], node.Type!);
}
