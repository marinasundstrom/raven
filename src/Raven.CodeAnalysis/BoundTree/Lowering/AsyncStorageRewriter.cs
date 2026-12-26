using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// The await rewriter owns suspension points. All child expressions go through
// its virtual visitor so storage rewriting never skips a nested suspension.
internal class AsyncStorageRewriter(SynthesizedAsyncStateMachineTypeSymbol machine) : StateMachinePatternRewriter
{
    private readonly TypeSymbol? _capturedSelf = AsyncReceiverAnalysis.CapturedSelf(machine.AsyncMethod);

    internal AsyncLocalStorage Storage { get; } = new(machine);

    public override BoundNode VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node) =>
        Storage.RewriteDeclaration(this, node);

    public override BoundNode VisitLocalAccess(BoundLocalAccess node) =>
        Storage.Find(node.Local) is { } field ? new BoundFieldAccess(field, node.Reason) : node;

    public override BoundNode VisitVariableExpression(BoundVariableExpression node) =>
        Storage.Find(node.Variable) is { } field ? new BoundFieldAccess(field, node.Reason) : node;

    public override BoundNode VisitLocalAssignmentExpression(BoundLocalAssignmentExpression node)
    {
        var right = VisitExpression(node.Right) ?? node.Right;
        return Storage.Find(node.Local) is { } field
            ? Storage.Assign(field, right)
            : node.Update(node.Local, node.LocalAccess, right, node.UnitType);
    }

    private SourceFieldSymbol? FindParameter(ParameterSymbol parameter)
    {
        var fields = machine.ParameterFieldMap;
        if (fields.TryGetValue(parameter, out var field))
            return field;

        // A substituted signature can expose a different parameter symbol.
        foreach (var (candidate, mapped) in fields)
        {
            if (string.Equals(candidate.Name, parameter.Name, StringComparison.Ordinal) &&
                SymbolEqualityComparer.Default.Equals(candidate.Type, parameter.Type))
                return mapped;
        }
        return null;
    }

    public override BoundNode VisitParameterAccess(BoundParameterAccess node) =>
        FindParameter(node.Parameter) is { } field ? Access(field, node.Reason) : node;

    public override BoundNode VisitAddressOfExpression(BoundAddressOfExpression node)
    {
        var field = node.Symbol switch
        {
            LocalSymbol local => Storage.Find(local),
            ParameterSymbol parameter => FindParameter(parameter),
            _ => null
        };
        if (field is not null)
        {
            var access = Access(field);
            return node.Update(field, field.Type, access.Receiver, access, node.IsOutDiscard, node.IsUntypedOutDeclaration);
        }

        // Member addresses store their receiver both directly and inside the
        // access. Visit it once, especially when it contains an await.
        var storage = VisitExpression(node.Storage) ?? node.Storage;
        var receiver = node.Storage is BoundMemberAccessExpression original &&
            ReferenceEquals(original.Receiver, node.Receiver) && storage is BoundMemberAccessExpression rewritten
            ? rewritten.Receiver
            : VisitExpression(node.Receiver) ?? node.Receiver;
        if (node.Symbol is FieldSymbol member)
            receiver = FieldReceiver(receiver, member);
        return node.Update(node.Symbol, node.ValueType, receiver, storage, node.IsOutDiscard, node.IsUntypedOutDeclaration);
    }

    private BoundMemberAccessExpression Access(FieldSymbol field, BoundExpressionReason reason = BoundExpressionReason.None) =>
        new(new BoundSelfExpression(machine), field, reason);

    public override BoundNode? VisitBaseExpression(BoundBaseExpression node)
    {
        if (node.Receiver is not null)
            return base.VisitBaseExpression(node);
        return machine.ThisField is { } field && node.Type is { } type
            ? node.Update(type, node.Reason, Access(field))
            : node;
    }

    public override BoundNode VisitSelfExpression(BoundSelfExpression node)
    {
        // A capturing lambda stores the closure frame in _this. The emitter
        // retrieves the original receiver from the frame.
        if ((_capturedSelf is not null && SymbolEqualityComparer.Default.Equals(node.Type, _capturedSelf)) ||
            SymbolEqualityComparer.Default.Equals(node.Type, machine))
            return node;

        return machine.ThisField is { } field ? Access(field, node.Reason) : node;
    }

    public override BoundNode VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
    {
        var receiver = VisitExpression(node.Receiver) ?? node.Receiver;
        var right = VisitExpression(node.Right) ?? node.Right;
        return node.Update(FieldReceiver(receiver, node.Field), node.Field, right, node.UnitType, node.RequiresReceiverAddress);
    }

    // An implicit instance field still belongs to the original receiver inside MoveNext.
    private BoundExpression? FieldReceiver(BoundExpression? receiver, FieldSymbol member) =>
        receiver is null && !member.IsStatic &&
        !SymbolEqualityComparer.Default.Equals(member.ContainingType, machine) &&
        machine.ThisField is { } field ? Access(field) : receiver;
}
