using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract class AsyncBodyPreparation(MethodSymbol owner, UseLoweringServices disposal) : BoundTreeRewriter
{
    private int _rewriteOrdinal;
    private int _awaitCount;
    private LoweredLabelUniquifier? _labels;

    protected MethodSymbol Owner { get; } = owner;

    protected abstract BoundStatement LowerStatement(BoundStatement statement);
    protected abstract BoundExpression LowerExpression(BoundExpression expression);
    protected abstract BoundBlockStatement LowerBlock(BoundBlockStatement block);

    internal BoundBlockStatement Rewrite(BoundBlockStatement body, BinaryOperatorServices operators,
        bool runtimeAsync, bool useExceptionHandling)
    {
        ArgumentNullException.ThrowIfNull(body);
        body = ConditionalCallRewriter.Rewrite(body);
        body = AsyncForLowerer.Rewrite(Owner, body, operators, disposal, useExceptionHandling);

        // Classic machines keep use declarations until awaits have been rewritten.
        // Runtime async can expose the protected regions before lowering expressions.
        var hasUse = AsyncCleanupAnalysis.Inspect(body).HasUsingDeclaration;
        if (runtimeAsync && hasUse)
            body = new AsyncUseDeclarationLowerer(disposal).Rewrite(body);

        body = (BoundBlockStatement)VisitStatement(body)!;
        if (!runtimeAsync)
            body = ImplicitReturnRewriter.RewriteIfNeeded(Owner.ReturnType, disposal.UnitTypeSymbol, body);

        return hasUse ? body : LowerBlock(body);
    }

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;

    public override BoundNode? VisitAwaitExpression(BoundAwaitExpression node)
    {
        _awaitCount++;
        return base.VisitAwaitExpression(node);
    }

    public override BoundNode? VisitBinaryExpression(BoundBinaryExpression node)
    {
        var left = VisitExpression(node.Left) ?? node.Left;
        var beforeRight = _awaitCount;
        var right = VisitExpression(node.Right) ?? node.Right;
        if (beforeRight == _awaitCount ||
            node.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr ||
            left.Type is not { } leftType || right.Type is not { } rightType)
            return node.Update(left, node.Operator, right);

        // MoveNext resumes with an empty evaluation stack. Snapshot even local
        // reads before the right side can mutate them, then let capture analysis
        // hoist only the values that live across suspension.
        var first = Temporary("left", leftType);
        var second = Temporary("right", rightType);
        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(first, left)]),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(second, right)]),
            new BoundExpressionStatement(node.Update(new BoundLocalAccess(first), node.Operator, new BoundLocalAccess(second)))
        ], disposal.UnitTypeSymbol);

        SourceLocalSymbol Temporary(string name, TypeSymbol type) => new(
            $"<{name}>__async{_rewriteOrdinal++}", type, false, Owner,
            Owner.ContainingType, Owner.ContainingNamespace, [Location.None], []);
    }

    public override BoundNode? VisitMatchStatement(BoundMatchStatement node)
    {
        var rewritten = (BoundMatchStatement?)base.VisitMatchStatement(node) ?? node;
        var lowered = LowerStatement(rewritten);
        return RewriteLoweredLabels(lowered);
    }

    public override BoundNode? VisitMatchExpression(BoundMatchExpression node)
    {
        var rewritten = (BoundMatchExpression?)base.VisitMatchExpression(node) ?? node;
        var lowered = LowerExpression(rewritten);
        return (BoundExpression)RewriteLoweredLabels(lowered);
    }

    public override BoundNode? VisitPropagateExpression(BoundPropagateExpression node)
    {
        // Propagation introduces early returns and protected regions. Expose
        // them before await rewriting so suspension dispatch and resource
        // cleanup see the same control flow as explicit source returns.
        var rewritten = (BoundPropagateExpression?)base.VisitPropagateExpression(node) ?? node;
        var lowered = LowerExpression(rewritten);
        return (BoundExpression)RewriteLoweredLabels(lowered);
    }

    private BoundNode RewriteLoweredLabels(BoundNode lowered)
    {
        return (_labels ??= new LoweredLabelUniquifier(Owner)).Rewrite(lowered, _rewriteOrdinal++);
    }

    private sealed class LoweredLabelUniquifier(MethodSymbol owner) : BoundTreeRewriter
    {
        private int _ordinal;
        private readonly Dictionary<LabelSymbol, LabelSymbol> _labelMap = new(SymbolEqualityComparer.Default);

        internal BoundNode Rewrite(BoundNode lowered, int ordinal)
        {
            _labelMap.Clear();
            _ordinal = ordinal;
            return Visit(lowered) ?? lowered;
        }

        public override LabelSymbol VisitLabel(LabelSymbol label)
        {
            if (_labelMap.TryGetValue(label, out var mapped))
                return mapped;

            var renamed = new LabelSymbolImplementation(
                $"{label.Name}__async{_ordinal}",
                label.ContainingSymbol ?? owner,
                label.ContainingType,
                label.ContainingNamespace,
                [Location.None],
                []);

            _labelMap[label] = renamed;
            return renamed;
        }
    }
}
