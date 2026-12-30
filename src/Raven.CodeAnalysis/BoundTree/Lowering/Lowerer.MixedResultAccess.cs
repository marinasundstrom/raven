namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitCarrierConditionalAccessExpression(BoundCarrierConditionalAccessExpression node)
    {
        if (node.CarrierKind == BoundCarrierKind.Result && _context.SupportsMixedResultAccess &&
            MixedResultAccessLowering.Rewrite(node, this) is { } rewritten)
            return VisitExpression(rewritten);

        return base.VisitCarrierConditionalAccessExpression(node);
    }
}
