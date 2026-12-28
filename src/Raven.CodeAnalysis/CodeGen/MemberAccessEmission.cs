using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class MemberAccessEmission
{
    internal static void Read(ExpressionGenerator host, BoundExpression? receiver, Symbol member, bool discard)
    {
        switch (member)
        {
            case StructuralFunctionPropertySymbol property:
                var type = receiver!.Type!;
                var clr = host.ResolveClrType(type);
                host.EmitPreservedValue(receiver);
                var local = AssignmentEmission.Save(host, clr);
                var il = host.ILGenerator;
                il.Emit(OpCodes.Call, host.GetMethodInfo(property.Binding.CurrentGetter));
                il.Emit(OpCodes.Ldloc, local);
                if (type is TypeParameterSymbol || type.IsValueType)
                    il.Emit(OpCodes.Box, clr);
                il.Emit(OpCodes.Callvirt, host.GetMethodInfo(property.Binding.Resolver));
                if (discard)
                    il.Emit(OpCodes.Pop);
                break;
            case PropertySymbol property:
                PropertyAccessEmission.Read(host, property, receiver, false, discard);
                break;
            case FieldSymbol field:
                FieldAccessEmission.ReadMember(host, receiver, field, false, discard);
                break;
            default:
                throw new InvalidOperationException($"Unsupported member access: {member}");
        }
    }

    internal static EmitInfo ReadPointer(ExpressionGenerator host, BoundPointerMemberAccessExpression access)
    {
        // Read x->A as (*x).A without copying the struct or synthesizing a member node.
        var type = access.PointerReceiver.Type is PointerTypeSymbol pointer
            ? pointer.PointedAtType : access.Member.ContainingType ?? access.Type!;
        var receiver = new BoundDereferenceExpression(access.PointerReceiver, type);
        if (access.Member is FieldSymbol field)
            return FieldAccessEmission.Read(host, receiver, field);

        Read(host, receiver, access.Member, discard: false);
        return EmitInfo.ForValue();
    }
}
