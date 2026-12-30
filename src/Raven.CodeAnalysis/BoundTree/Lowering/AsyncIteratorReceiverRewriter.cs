namespace Raven.CodeAnalysis;

internal sealed class AsyncIteratorReceiverRewriter(
    NamedTypeSymbol asyncStateMachine, NamedTypeSymbol iteratorType, FieldSymbol iteratorField) : BoundTreeRewriter
{
    internal BoundBlockStatement Rewrite(BoundBlockStatement body) => (BoundBlockStatement)VisitBlockStatement(body)!;

    public override BoundNode? VisitFieldAccess(BoundFieldAccess node)
    {
        if (node.Receiver is not null || node.Field.IsStatic ||
            !SymbolEqualityComparer.Default.Equals(node.Field.ContainingType, iteratorType))
            return base.VisitFieldAccess(node);

        return node.Update(CapturedIterator(), node.Field, node.Reason);
    }

    public override BoundNode? VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
    {
        // Explicit receivers can designate another iterator. Visit their self references normally.
        if (node.Receiver is not null || node.Field.IsStatic ||
            !SymbolEqualityComparer.Default.Equals(node.Field.ContainingType, iteratorType))
            return base.VisitFieldAssignmentExpression(node);

        var right = VisitExpression(node.Right) ?? node.Right;
        return node.Update(CapturedIterator(), node.Field, right, node.UnitType, node.RequiresReceiverAddress);
    }

    public override BoundNode VisitSelfExpression(BoundSelfExpression node) =>
        SymbolEqualityComparer.Default.Equals(node.Type, iteratorType) ? CapturedIterator() : node;

    private BoundMemberAccessExpression CapturedIterator() => new(new BoundSelfExpression(asyncStateMachine), iteratorField);
}
