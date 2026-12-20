using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool FieldAddress(BoundExpression? receiver, FieldSymbol field, SyntaxNode syntax)
    {
        if (capabilities?.Allows(LinearInstructionKind.FieldAddress) != true || field.IsReadOnly ||
            field.ContainingType?.OriginalDefinition is not SourceNamedTypeSymbol || !memberAccess.SupportsField(field))
            return Reject("unsupported mutable source field address", syntax);
        if (!Receiver(receiver, field.ContainingType, syntax)) return false;
        instructions.Add(new(LinearInstructionKind.FieldAddress, syntax, Field: field));
        return true;
    }

    private bool LowerIndirectAddress(BoundExpression expression)
    {
        // An unmanaged pointer is already an address. Loading its value must
        // not take the address of its local or parameter storage instead.
        if (expression.Type is PointerTypeSymbol && expression is not BoundAddressOfExpression)
        {
            if (capabilities?.AllowsUnmanagedPointers != true)
                return Reject("target does not support unmanaged pointers", Syntax(expression));
            return LowerValue(expression);
        }
        return LowerReference(expression);
    }

    private bool LowerReference(BoundExpression expression)
    {
        if (capabilities?.AllowsManagedReferences != true) return Reject("target does not support managed references", Syntax(expression));
        if (expression is BoundLocalAccess { Type: AddressTypeSymbol } referenceLocal &&
            locals.TryGetSlot(referenceLocal.Local, out var referenceSlot))
        {
            Add(LinearInstructionKind.LoadLocal, Syntax(expression), referenceSlot);
            return true;
        }
        if (expression is BoundAddressOfExpression { Storage: BoundSelfExpression } && !frame.IsStatic)
        {
            Add(LinearInstructionKind.Receiver, Syntax(expression));
            return true;
        }
        if (expression is BoundAddressOfExpression { Storage: BoundArrayAccessExpression arrayStorage })
            return arrays.Read(ref this, arrayStorage, Syntax(arrayStorage), address: true);
        if (expression is BoundAddressOfExpression { Storage: BoundDereferenceExpression dereferencedStorage })
            return LowerIndirectAddress(dereferencedStorage.Reference);

        var symbol = expression is BoundAddressOfExpression address ? address.Symbol : expression is BoundParameterAccess parameter ? parameter.Parameter : null;
        if (symbol is FieldSymbol field && expression is BoundAddressOfExpression fieldAddress)
            return FieldAddress(fieldAddress.Storage is BoundFieldAccess access ? access.Receiver : fieldAddress.Receiver, field, Syntax(expression));
        if (symbol is LocalSymbol local)
        {
            if (!locals.TryGetSlot(local, out var slot))
            {
                // Inline out declarations have a local symbol but no declaration statement.
                if (!SymbolEqualityComparer.Default.Equals(local.ContainingSymbol, source) ||
                    !TryType(local.Type, false, out var localType) || !capabilities.Allows(localType))
                    return Reject("unsupported or captured addressed local", Syntax(expression));
                slot = locals.Reserve(localType);
                locals.Bind(local, slot);
            }
            Add(LinearInstructionKind.LocalAddress, Syntax(expression), slot); return true;
        }
        if (symbol is ParameterSymbol value && value.RefKind == RefKind.None && capabilities.Allows(LinearInstructionKind.ArgumentAddress))
        {
            int ordinal = frame.ArgumentIndex(value);
            if (ordinal < 0) return Reject("captured value parameter address", Syntax(expression));
            Add(LinearInstructionKind.ArgumentAddress, Syntax(expression), ordinal); return true;
        }
        if (symbol is ParameterSymbol reference && reference.RefKind is RefKind.Ref or RefKind.Out)
        {
            int ordinal = frame.ArgumentIndex(reference);
            if (ordinal < 0) return Reject("captured reference parameter", Syntax(expression));
            Add(LinearInstructionKind.Argument, Syntax(expression), ordinal); return true;
        }
        return Reject("only owned locals or ref/out parameter addresses: " + expression.GetType().Name + " (" + symbol?.ToDisplayString() + ")", Syntax(expression));
    }
}
