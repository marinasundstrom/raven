namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitIndexerAccessExpression(BoundIndexerAccessExpression node)
        => new StorageAccessLowering(this).RewriteIndexer(node) ?? base.VisitIndexerAccessExpression(node);

    public override BoundNode? VisitIndexerAssignmentExpression(BoundIndexerAssignmentExpression node)
        => new StorageAccessLowering(this).RewriteIndexerAssignment(node) ?? base.VisitIndexerAssignmentExpression(node);
}
