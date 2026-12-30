using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly struct StorageAccessLowering(BoundTreeRewriter visitor)
{
    internal BoundExpression? RewriteIndexer(BoundIndexerAccessExpression node)
        => RewriteCaptures(node, null, node.Type!);

    internal BoundExpression? RewriteIndexerAssignment(BoundIndexerAssignmentExpression node)
        => RewriteCaptures(node.Left, node.Right, node.UnitType);

    private BoundExpression? RewriteCaptures(BoundIndexerAccessExpression node, BoundExpression? right, TypeSymbol resultType)
    {
        // The bound node already snapshots captures into an immutable array.
        var captures = node.Captures.ToImmutableArray();
        if (captures.IsEmpty)
            return null;

        var access = new BoundIndexerAccessExpression(node.Receiver, node.Arguments, node.Indexer);
        BoundExpression tail = right is null ? access : new BoundIndexerAssignmentExpression(access, right, resultType);
        var statements = captures.Add(new BoundExpressionStatement(tail));
        return visitor.VisitExpression(new BoundBlockExpression(statements, resultType));
    }

    private BoundExpression StorageReceiver(BoundExpression receiver, TupleFieldSymbol field)
    {
        var result = (BoundExpression)visitor.Visit(receiver)!;
        foreach (var rest in field.StoragePath)
            result = new BoundMemberAccessExpression(result, rest);
        return result;
    }

    internal BoundExpression? RewriteMember(BoundMemberAccessExpression node)
        => node.Receiver is { } receiver && node.Member is TupleFieldSymbol { StoragePath.IsDefaultOrEmpty: false } field
            ? new BoundMemberAccessExpression(StorageReceiver(receiver, field), field.UnderlyingField, node.Reason)
            : null;

    internal BoundExpression? RewriteField(BoundFieldAccess node)
        => node.Receiver is { } receiver && node.Field is TupleFieldSymbol { StoragePath.IsDefaultOrEmpty: false } field
            ? new BoundFieldAccess(StorageReceiver(receiver, field), field.UnderlyingField, node.Reason)
            : null;

    internal BoundExpression? RewriteFieldAssignment(BoundFieldAssignmentExpression node)
        => node.Receiver is { } receiver && node.Field is TupleFieldSymbol { StoragePath.IsDefaultOrEmpty: false } field
            ? new BoundFieldAssignmentExpression(StorageReceiver(receiver, field), field.UnderlyingField,
                (BoundExpression)visitor.Visit(node.Right)!, node.UnitType, requiresReceiverAddress: true)
            : null;
}
