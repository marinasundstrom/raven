namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitMemberAccessExpression(BoundMemberAccessExpression node)
        => new StorageAccessLowering(this).RewriteMember(node) ?? base.VisitMemberAccessExpression(node);

    public override BoundNode? VisitFieldAccess(BoundFieldAccess node)
        => new StorageAccessLowering(this).RewriteField(node) ?? base.VisitFieldAccess(node);

    public override BoundNode? VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
        => new StorageAccessLowering(this).RewriteFieldAssignment(node) ?? base.VisitFieldAssignmentExpression(node);
}
