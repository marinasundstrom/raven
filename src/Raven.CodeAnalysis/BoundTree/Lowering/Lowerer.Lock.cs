namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitLockStatement(BoundLockStatement node)
    {
        // Binding reports an unsupported monitor contract at the lock expression.
        if (_context.GetLockMethods() is not { } methods)
            return node;

        return new LockLowering(this, this).Lower(node, methods);
    }
}
