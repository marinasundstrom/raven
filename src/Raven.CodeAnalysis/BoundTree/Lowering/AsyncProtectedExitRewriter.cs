using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed class AsyncProtectedExitRewriter(
    LocalSymbol exitKind,
    LocalSymbol? returnValue,
    LabelSymbol exitLabel,
    IReadOnlyDictionary<LabelSymbol, int> gotoIds,
    TypeSymbol unitType) : BoundTreeRewriter
{
    // Zero means fallthrough, one means return. Jumps follow in first-use order.
    internal static int GotoId(int index) => index + 2;

    internal static BoundBlockStatement Rewrite(BoundBlockStatement body, AsyncProtectedExits exits,
        LocalSymbol exitKind, LocalSymbol? returnValue, LabelSymbol exitLabel, TypeSymbol unitType)
    {
        var targets = exits.ExternalGotoTargets;
        if (!exits.HasReturn && targets.IsEmpty)
            return body;

        var ids = new Dictionary<LabelSymbol, int>(targets.Length, SymbolEqualityComparer.Default);
        for (var index = 0; index < targets.Length; index++)
            ids.Add(targets[index], GotoId(index));

        var rewriter = new AsyncProtectedExitRewriter(exitKind, returnValue, exitLabel, ids, unitType);
        return (BoundBlockStatement)rewriter.VisitBlockStatement(body)!;
    }

    public override BoundNode? VisitReturnStatement(BoundReturnStatement node)
    {
        var payload = node.Expression is not null && returnValue is not null
            ? Assign(returnValue, VisitExpression(node.Expression)!)
            : null;
        return Transfer(1, payload);
    }

    public override BoundNode? VisitGotoStatement(BoundGotoStatement node)
        => gotoIds.TryGetValue(node.Target, out var id) ? Transfer(id) : node;

    public override BoundNode? VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
    {
        if (!gotoIds.TryGetValue(node.Target, out var id))
            return base.VisitConditionalGotoStatement(node);

        var condition = VisitExpression(node.Condition)!;
        var transfer = Transfer(id);
        return node.JumpIfTrue
            ? new BoundIfStatement(condition, transfer)
            : new BoundIfStatement(condition, new BoundBlockStatement([]), transfer);
    }

    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;

    private BoundBlockStatement Transfer(int id, BoundStatement? payload = null)
    {
        var save = Assign(exitKind, new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, id, exitKind.Type));
        var jump = new BoundGotoStatement(exitLabel);
        return new BoundBlockStatement(payload is null
            ? ImmutableArray.Create<BoundStatement>(save, jump)
            : ImmutableArray.Create<BoundStatement>(payload, save, jump));
    }

    private BoundStatement Assign(LocalSymbol local, BoundExpression value)
        => new BoundExpressionStatement(new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, unitType));
}
