using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearAssignments(MethodSymbol source, LinearBodyTypes types,
    LinearBodyMembers members, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool Field<T>(ref T emitter, BoundExpression? receiver, FieldSymbol member, BoundExpression value,
        SyntaxNode syntax, bool atStatementBoundary) where T : LinearAssignmentEmitter
    {
        if (!members.TryFieldStorage(member, out var valueType))
            return emitter.RejectAssignment("unsupported instance field assignment", syntax);
        var expected = member.Type;
        if (member.IsStatic)
        {
            if (!emitter.AssignedValue(value, expected, atStatementBoundary)) return false;
        }
        else
        {
            if (member.ContainingType is not { } owner)
                return emitter.RejectAssignment("unsupported instance field assignment", syntax);
            if (owner.IsReferenceType)
            {
                // Async dispatch can resume inside the value. Reload generated self
                // afterwards, but evaluate ordinary receivers before the value.
                var reloadSelf = owner.OriginalDefinition is SynthesizedAsyncStateMachineTypeSymbol &&
                    receiver is null or BoundSelfExpression;
                if (!types.TryType(owner, false, out var receiverType))
                    return emitter.RejectAssignment("unsupported field assignment storage", syntax);
                var receiverSlot = -1;
                if (!reloadSelf)
                {
                    if (!emitter.AssignmentReceiver(receiver, owner, syntax)) return false;
                    receiverSlot = LinearOperands.Store(builder, locals, receiverType, syntax);
                }
                if (!emitter.AssignedValue(value, expected, atStatementBoundary)) return false;
                var valueSlot = LinearOperands.Store(builder, locals, valueType, syntax);
                if (reloadSelf)
                {
                    if (!emitter.AssignmentReceiver(receiver, owner, syntax)) return false;
                }
                else builder.Emit(LinearInstructionKind.LoadLocal, syntax, receiverSlot);
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, valueSlot);
            }
            else if (!emitter.AssignmentReceiver(receiver, owner, syntax) || !emitter.AssignedValue(value, expected, false))
                return false;
        }
        builder.Add(new(LinearInstructionKind.StoreField, syntax, Field: member));
        return true;
    }

    private void CallSetter(MethodSymbol setter, BoundExpression? receiver, SyntaxNode syntax)
    {
        var kind = setter.IsStatic ? LinearInstructionKind.Call : LinearBodyMembers.InstanceCallKind(setter, receiver);
        builder.Emit(kind, syntax, method: setter);
    }

    internal bool Property<T>(ref T emitter, BoundPropertyAssignmentExpression assignment, SyntaxNode syntax,
        bool atStatementBoundary) where T : LinearAssignmentEmitter
    {
        var property = assignment.Property;
        var receiver = assignment.Receiver;
        // Calling a setter here would expose the uninitialized value receiver.
        if (source.MethodKind == MethodKind.Constructor && source.ContainingType?.IsValueType == true &&
            property is SourcePropertySymbol { IsAutoProperty: true, BackingField: { } backing } &&
            receiver is null or BoundSelfExpression && SymbolEqualityComparer.Default.Equals(backing.ContainingType, source.ContainingType))
            return Field(ref emitter, receiver, backing, assignment.Right, syntax, atStatementBoundary);
        if (property.SetMethod is not { } setter || !members.SupportsPropertyCall(setter) ||
            !emitter.AssignmentPropertyReceiver(receiver, setter, syntax) || !emitter.AssignedValue(assignment.Right, property.Type, false))
            return emitter.RejectAssignment("unsupported property assignment", syntax);
        CallSetter(setter, receiver, syntax);
        return true;
    }

    internal bool Indexer<T>(ref T emitter, BoundIndexerAssignmentExpression assignment, SyntaxNode syntax) where T : LinearAssignmentEmitter
    {
        var access = assignment.Left;
        if (access.Indexer.SetMethod is not { } setter || !emitter.AssignmentIndexer(access, setter) ||
            !emitter.AssignedValue(assignment.Right, access.Indexer.Type, false))
            return emitter.RejectAssignment("unsupported indexed property assignment", syntax);
        CallSetter(setter, access.Receiver, syntax);
        return true;
    }

    internal bool Indirect<T>(ref T emitter, BoundByRefAssignmentExpression assignment, SyntaxNode syntax,
        bool atStatementBoundary) where T : LinearAssignmentEmitter
    {
        var reference = assignment.Reference;
        var value = assignment.Right;
        if (atStatementBoundary && value is not (BoundLiteralExpression or BoundLocalAccess or BoundParameterAccess or BoundDefaultValueExpression) &&
            BoundNodeFacts.ContainsControlTransfer(value))
        {
            // Save the selected destination before a value block can leave the method.
            if (types.Capabilities is not { } target ||
                !target.Allows(LinearInstructionKind.StoreLocal) || !target.Allows(LinearInstructionKind.LoadLocal) ||
                !LinearOperands.TrySpillStorage(types, assignment.ElementType, out var storage))
                return emitter.RejectAssignment("unsupported indirect assignment storage", syntax);

            // Ref/out argument slots keep their address for the duration of the call.
            var destination = -1;
            if (reference is not BoundParameterAccess { Parameter.RefKind: RefKind.Ref or RefKind.Out })
            {
                if (!emitter.AssignmentAddress(reference))
                    return false;
                var address = storage with { IsByReference = true };
                if (reference is { Type: PointerTypeSymbol pointer } and not BoundAddressOfExpression)
                {
                    if (!LinearOperands.TrySpillStorage(types, pointer, out address))
                        return emitter.RejectAssignment("unsupported pointer assignment storage", syntax);
                }
                else if (!target.AllowsManagedReferences || !target.Allows(address))
                    return emitter.RejectAssignment("unsupported managed reference storage", syntax);

                destination = LinearOperands.Store(builder, locals, address, syntax);
            }

            if (!emitter.AssignedValue(value, assignment.ElementType, true))
                return false;
            var result = LinearOperands.Store(builder, locals, storage, syntax);
            if (destination >= 0)
                builder.Emit(LinearInstructionKind.LoadLocal, syntax, destination);
            else if (!emitter.AssignmentAddress(reference))
                return false;
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, result);
        }
        else if (!emitter.AssignmentAddress(reference) || !emitter.AssignedValue(value, null, false))
            return false;

        builder.Add(new(LinearInstructionKind.StoreIndirect, syntax, Type: assignment.ElementType));
        return true;
    }

    internal bool Local<T>(ref T emitter, BoundLocalAssignmentExpression assignment, BoundStatement statement,
        bool atStatementBoundary) where T : LinearAssignmentEmitter
    {
        var local = assignment.Local;
        if (!locals.TryGetSlot(local, out var slot))
            return emitter.RejectAssignment("undeclared local", emitter.AssignmentSyntax(statement));
        if (!emitter.AssignedValue(assignment.Right, local.Type, atStatementBoundary)) return false;
        builder.Emit(LinearInstructionKind.StoreLocal, emitter.AssignmentSyntax(assignment), slot);
        return true;
    }
}
