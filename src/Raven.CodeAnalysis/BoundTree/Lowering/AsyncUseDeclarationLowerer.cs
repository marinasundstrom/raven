using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal sealed class AsyncUseDeclarationLowerer(UseLoweringServices services) : BoundTreeRewriter
{
    internal BoundBlockStatement Rewrite(BoundBlockStatement body)
        => (BoundBlockStatement)VisitBlockStatement(body)!;

    public override BoundNode DefaultVisit(BoundNode boundNode) => boundNode;

    // Each callable chooses its own synchronous or asynchronous disposal protocol.
    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode? VisitFunctionStatement(BoundFunctionStatement node) => node;

    public override BoundNode? VisitBlockStatement(BoundBlockStatement node)
    {
        if (node is null)
            return null;

        var scope = RewriteScope(node.Statements, node.LocalsToDispose);
        return new BoundBlockStatement(scope.Statements, scope.LocalsToDispose, node.IntroduceILScope);
    }

    public override BoundNode? VisitBlockExpression(BoundBlockExpression node)
    {
        if (node is null)
            return null;

        var scope = RewriteScope(node.Statements, node.LocalsToDispose);
        return new BoundBlockExpression(scope.Statements, node.UnitType, scope.LocalsToDispose, node.IntroduceILScope);
    }

    private UseScope RewriteScope(IEnumerable<BoundStatement> statements, ImmutableArray<LocalSymbol> locals)
    {
        var items = statements.ToImmutableArray();
        ImmutableArray<BoundStatement>.Builder? changes = null;
        for (var index = 0; index < items.Length; index++)
        {
            var original = items[index];
            var rewritten = VisitStatement(original) ?? original;
            if (!ReferenceEquals(rewritten, original))
            {
                changes ??= items.ToBuilder();
                changes[index] = rewritten;
            }
        }

        return new UseDeclarationLowering(services, UseDisposalMode.Await)
            .Rewrite(changes?.MoveToImmutable() ?? items, locals);
    }
}
