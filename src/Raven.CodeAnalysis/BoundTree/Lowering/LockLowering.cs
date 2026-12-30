using System.Collections.Immutable;

using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal readonly struct LockLowering(BoundTreeRewriter visitor, ObjectCreationLoweringServices services)
{
    internal BoundBlockStatement Lower(BoundLockStatement node, LockMethods methods)
    {
        var gate = visitor.VisitExpression(node.Expression)!;
        var body = visitor.VisitStatement(node.Body)!;
        var local = services.Temporary("lock", gate.Type!, false);
        var access = services.ConvertValue(new BoundLocalAccess(local), methods.Enter.Parameters[0].Type);
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, gate)]);
        var enter = new BoundExpressionStatement(new BoundInvocationExpression(methods.Enter, [access]));
        var exit = new BoundExpressionStatement(new BoundInvocationExpression(methods.Exit, [access]));
        var tryBlock = body as BoundBlockStatement ?? new BoundBlockStatement([body]);
        var cleanup = new BoundBlockStatement([exit]);
        return new BoundBlockStatement([
            declaration,
            enter,
            new BoundTryStatement(tryBlock, ImmutableArray<BoundCatchClause>.Empty, cleanup)
        ]);
    }
}
