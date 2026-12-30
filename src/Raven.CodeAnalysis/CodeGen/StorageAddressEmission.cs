using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StorageAddressEmission
{
    internal static EmitInfo TryEmit(ExpressionGenerator host, BoundExpression expression)
    {
        switch (expression)
        {
            case BoundDereferenceExpression dereference:
                // The reference already addresses the original storage.
                host.EmitPreservedValue(dereference.Reference);
                return EmitInfo.ForAddress();
            case BoundPointerMemberAccessExpression { Member: FieldSymbol field } pointer:
                host.EmitPreservedValue(pointer.PointerReceiver);
                ReceiverAddressEmission.EmitFieldAddress(host, field);
                return EmitInfo.ForAddress(field);
            case BoundLocalAccess local:
                return VariableAccessEmission.EmitLocal(host, local.Local, address: true);
            case BoundParameterAccess parameter:
                VariableAccessEmission.EmitParameterAddress(host, parameter.Parameter);
                return EmitInfo.ForAddress(parameter.Parameter);
            case BoundSelfExpression when !host.MethodSymbol.IsStatic && host.MethodSymbol.ContainingType?.IsValueType == true:
                host.ILGenerator.Emit(OpCodes.Ldarg_0);
                return EmitInfo.ForAddress();
            case BoundFieldAccess access:
                Field(host, access.Receiver, access.Field);
                return EmitInfo.ForAddress(access.Field);
            case BoundMemberAccessExpression { Member: FieldSymbol member } when ReceiverAddressEmission.TryEmit(host, expression):
                return EmitInfo.ForAddress(member);
            case BoundArrayAccessExpression element:
                ArrayAccessEmission.Address(host, element);
                return EmitInfo.ForAddress();
            default:
                return EmitInfo.None;
        }
    }

    internal static void Emit(ExpressionGenerator host, BoundAddressOfExpression address)
    {
        switch (address.Symbol)
        {
            case LocalSymbol local:
                if (VariableAccessEmission.TryLoadCapture(host, local, address: true))
                    return;

                var slot = host.GetLocal(local);
                if (slot is null)
                {
                    slot = host.ILGenerator.DeclareLocal(host.ResolveClrType(local.Type));
                    slot.SetLocalSymInfo(local.Name);
                    host.AddLocal(local, slot);
                }
                host.ILGenerator.Emit(OpCodes.Ldloca, slot);
                break;
            case ParameterSymbol parameter:
                VariableAccessEmission.EmitParameterAddress(host, parameter);
                break;
            case FieldSymbol field:
                Field(host, address.Receiver, field);
                break;
            case TypeSymbol:
                if (host.MethodSymbol.IsStatic)
                    throw new NotSupportedException("Cannot take the address of 'self' in a static context.");
                host.ILGenerator.Emit(OpCodes.Ldarg_0);
                break;
            case null when address.Storage is BoundArrayAccessExpression element:
                ArrayAccessEmission.Address(host, element);
                break;
            default:
                throw new NotSupportedException($"Cannot take address of: {address.Symbol}");
        }
    }

    private static void Field(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol field)
    {
        var owner = field.ContainingType;
        if (!field.IsStatic)
        {
            if (receiver is null || (owner?.IsValueType == true && receiver is BoundSelfExpression or BoundBaseExpression))
            {
                if (host.MethodSymbol.IsStatic)
                    throw new NotSupportedException($"Cannot take address of instance field '{field.Name}' in a static context.");
                host.ILGenerator.Emit(OpCodes.Ldarg_0);
            }
            else if (owner?.IsReferenceType == true)
                ReceiverAddressEmission.EmitReferenceOwner(host, receiver, field);
            else if (!ReceiverAddressEmission.TryEmitValue(host, receiver, receiver.Type, owner))
            {
                host.EmitPreservedValue(receiver);
                ReceiverAddressEmission.SpillValue(host, receiver.Type, owner);
            }
        }
        ReceiverAddressEmission.EmitFieldAddress(host, field);
    }

    internal static void Load(ExpressionGenerator host, BoundDereferenceExpression node)
    {
        host.EmitPreservedValue(node.Reference);
        IndirectAccessEmission.Load(host, node.ElementType);
    }
}
