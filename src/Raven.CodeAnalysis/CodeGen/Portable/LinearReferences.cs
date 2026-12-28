using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearReferences(MethodSymbol source, LinearBodyFrame frame,
    LinearBodyTypes types, LinearBodyMembers members, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool FieldAddress<T>(ref T emitter, BoundExpression? receiver, FieldSymbol member, SyntaxNode syntax) where T : LinearReferenceEmitter
    {
        var owner = member.ContainingType;
        if (types.Capabilities?.Allows(LinearInstructionKind.FieldAddress) != true || member.IsStatic || member.IsReadOnly ||
            owner?.OriginalDefinition is not SourceNamedTypeSymbol || !members.SupportsField(member))
            return emitter.RejectReference("unsupported mutable source field address", syntax);
        if (!emitter.FieldReceiver(receiver, owner, syntax)) return false;
        builder.Add(new(LinearInstructionKind.FieldAddress, syntax, Field: member));
        return true;
    }

    internal bool Indirect<T>(ref T emitter, BoundExpression expression) where T : LinearReferenceEmitter
    {
        // A pointer already holds the address. Do not address its storage.
        if (expression.Type is PointerTypeSymbol && expression is not BoundAddressOfExpression)
        {
            if (types.Capabilities?.AllowsUnmanagedPointers != true)
                return emitter.RejectReference("target does not support unmanaged pointers", emitter.ReferenceSyntax(expression));
            return emitter.PointerValue(expression);
        }
        return Lower(ref emitter, expression);
    }

    internal bool Lower<T>(ref T emitter, BoundExpression expression) where T : LinearReferenceEmitter
    {
        var syntax = emitter.ReferenceSyntax(expression);
        if (types.Capabilities is not { AllowsManagedReferences: true } target)
            return emitter.RejectReference("target does not support managed references", syntax);
        if (expression is BoundLocalAccess { Type: AddressTypeSymbol } referenceLocal &&
            locals.TryGetSlot(referenceLocal.Local, out var referenceSlot))
        {
            builder.Emit(LinearInstructionKind.LoadLocal, syntax, referenceSlot);
            return true;
        }

        Symbol? symbol = null;
        if (expression is BoundAddressOfExpression address)
        {
            var storage = address.Storage;
            if (storage is BoundSelfExpression && !frame.IsStatic)
            {
                builder.Emit(LinearInstructionKind.Receiver, syntax);
                return true;
            }
            if (storage is BoundArrayAccessExpression array)
                return emitter.ArrayAddress(array);
            if (storage is BoundDereferenceExpression dereference)
                return Indirect(ref emitter, dereference.Reference);
            symbol = address.Symbol;
            if (symbol is FieldSymbol member)
            {
                var receiver = storage is BoundFieldAccess access ? access.Receiver : address.Receiver;
                return FieldAddress(ref emitter, receiver, member, syntax);
            }
        }
        else if (expression is BoundParameterAccess access)
            symbol = access.Parameter;

        if (symbol is LocalSymbol local)
        {
            if (!locals.TryGetSlot(local, out var slot))
            {
                // Inline out declarations have no declaration statement.
                if (!SymbolEqualityComparer.Default.Equals(local.ContainingSymbol, source) ||
                    !types.TryType(local.Type, false, out var localType) || !target.Allows(localType))
                    return emitter.RejectReference("unsupported or captured addressed local", syntax);
                slot = locals.Reserve(localType);
                locals.Bind(local, slot);
            }
            builder.Emit(LinearInstructionKind.LocalAddress, syntax, slot);
            return true;
        }
        if (symbol is ParameterSymbol parameter)
        {
            var kind = parameter.RefKind;
            if (kind == RefKind.None && target.Allows(LinearInstructionKind.ArgumentAddress))
            {
                var ordinal = frame.ArgumentIndex(parameter);
                if (ordinal < 0) return emitter.RejectReference("captured value parameter address", syntax);
                builder.Emit(LinearInstructionKind.ArgumentAddress, syntax, ordinal);
                return true;
            }
            if (kind is RefKind.Ref or RefKind.Out)
            {
                var ordinal = frame.ArgumentIndex(parameter);
                if (ordinal < 0) return emitter.RejectReference("captured reference parameter", syntax);
                builder.Emit(LinearInstructionKind.Argument, syntax, ordinal);
                return true;
            }
        }
        return emitter.RejectReference("only owned locals or ref/out parameter addresses: " + expression.GetType().Name + " (" + symbol?.ToDisplayString() + ")", syntax);
    }
}
