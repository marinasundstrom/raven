using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ReceiverAddressEmission
{
    internal static void EmitReceiver(ExpressionGenerator host, BoundExpression? receiver, Symbol member, bool alreadyLoaded)
    {
        if (alreadyLoaded || member.IsStatic)
            return;

        if (receiver is not null)
            host.EmitPreservedValue(receiver);
        else if (host.MethodSymbol.IsStatic)
            throw new InvalidOperationException($"Instance member '{member.Name}' requires a receiver.");
        else
            host.ILGenerator.Emit(OpCodes.Ldarg_0);
    }

    internal static void EmitReferenceOwner(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol member,
        bool alreadyLoaded = false)
    {
        EmitReceiver(host, receiver, member, alreadyLoaded);
        // CLI field instructions require an object reference even for a class-constrained T.
        if (!member.IsStatic && receiver?.Type is TypeParameterSymbol parameter)
            host.ILGenerator.Emit(OpCodes.Box, Generator.InstantiateType(host.ResolveClrType(parameter)));
    }

    internal static bool TryEmitValue(ExpressionGenerator host, BoundExpression? receiver, TypeSymbol? runtimeType, TypeSymbol? declaredType)
    {
        var type = runtimeType ?? declaredType;
        if (type is TypeParameterSymbol &&
            receiver is BoundParameterAccess { Parameter.RefKind: RefKind.Ref or RefKind.Out } parameter)
        {
            VariableAccessEmission.EmitParameterAddress(host, parameter.Parameter);
            return true;
        }

        return type?.IsValueType == true && TryEmit(host, receiver);
    }

    // An open T can be a struct or a reference in a covariant array.
    internal static bool TryEmitConstrained(ExpressionGenerator host, BoundExpression? receiver)
    {
        if (receiver is BoundArrayAccessExpression element)
        {
            ArrayAccessEmission.Address(host, element, constrainedReceiver: true);
            return true;
        }

        return receiver is not BoundParameterAccess { Parameter.RefKind: RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter } &&
            TryEmit(host, receiver);
    }

    internal static bool TryEmit(ExpressionGenerator host, BoundExpression? receiver)
    {
        switch (receiver)
        {
            case null or BoundSelfExpression or BoundBaseExpression:
                if (receiver is BoundSelfExpression instance && host.MethodBodyGenerator.LambdaClosure is not null &&
                    VariableAccessEmission.TryLoadCapture(host, instance.Symbol ?? instance.Type, address: true))
                    return true;
                if (host.MethodSymbol.IsStatic)
                    return false;
                host.ILGenerator.Emit(OpCodes.Ldarg_0);
                return true;

            case BoundAddressOfExpression address:
                StorageAddressEmission.Emit(host, address);
                return true;

            case BoundDereferenceExpression dereference:
                host.EmitExpression(dereference.Reference);
                return true;

            case BoundLocalAccess local:
                if (VariableAccessEmission.TryLoadCapture(host, local.Local, address: true))
                    return true;
                var slot = host.GetLocal(local.Local);
                if (slot is null)
                    return false;
                host.ILGenerator.Emit(OpCodes.Ldloca, slot);
                return true;

            case BoundParameterAccess parameter:
                VariableAccessEmission.EmitParameterAddress(host, parameter.Parameter);
                return true;

            case BoundArrayAccessExpression element:
                ArrayAccessEmission.Address(host, element);
                return true;

            case BoundFieldAccess access:
                return TryEmitField(host, access.Receiver, access.Field);

            case BoundMemberAccessExpression { Member: FieldSymbol member } access:
                return TryEmitField(host, access.Receiver, member);

            default:
                return false;
        }
    }

    private static bool TryEmitField(ExpressionGenerator host, BoundExpression? owner, FieldSymbol member)
    {
        if (member.IsConst || member.IsReadOnly && !IsInitializing(host.MethodSymbol, member, owner))
            return false;

        if (!member.IsStatic)
        {
            // A class owner supplies its object, not the address of the reference slot.
            if (member.ContainingType?.IsValueType == false && owner is not null)
                EmitReferenceOwner(host, owner, member);
            else if (!TryEmit(host, owner))
                return false;
        }

        EmitFieldAddress(host, member);
        return true;
    }

    private static bool IsInitializing(MethodSymbol method, FieldSymbol member, BoundExpression? owner)
        => SymbolEqualityComparer.Default.Equals(method.ContainingType, member.ContainingType) &&
            (member.IsStatic
                ? method.MethodKind == MethodKind.StaticConstructor
                : method.MethodKind == MethodKind.Constructor && owner is null or BoundSelfExpression);

    internal static void EmitFieldAddress(ExpressionGenerator host, FieldSymbol member)
    {
        host.ILGenerator.Emit(member.IsStatic ? OpCodes.Ldsflda : OpCodes.Ldflda, host.GetField(member));
        if (AsyncInvestigationEmission.Label(host, member) is { } label)
        {
            host.ILGenerator.Emit(OpCodes.Dup);
            AsyncInvestigationEmission.Log(host, label, "addr");
        }
    }

    internal static void SpillValue(ExpressionGenerator host, TypeSymbol? runtimeType, TypeSymbol? declaredType = null)
    {
        var type = runtimeType ?? declaredType;
        if (type is null || !type.IsValueType)
            return;

        var clr = host.ResolveClrType(type);
        if (clr.ContainsGenericParameters && declaredType is not null && !ReferenceEquals(type, declaredType))
        {
            var declared = host.ResolveClrType(declaredType);
            if (!declared.ContainsGenericParameters)
                clr = declared;
        }

        var il = host.ILGenerator;
        var temporary = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, temporary);
        il.Emit(OpCodes.Ldloca, temporary);
    }
}
