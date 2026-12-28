using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StackAllocationEmission
{
    internal static void Emit(ExpressionGenerator host, BoundStackAllocExpression node)
    {
        var il = host.ILGenerator;
        host.EmitPreservedValue(node.Count);
        IILocal? count = null;
        if (node.AllocationType is not PointerTypeSymbol)
        {
            il.Emit(OpCodes.Dup);
            count = AssignmentEmission.Save(host, typeof(int));
        }

        il.Emit(OpCodes.Conv_U);
        il.Emit(OpCodes.Sizeof, host.ResolveClrType(node.ElementType));
        il.Emit(OpCodes.Mul_Ovf_Un);
        il.Emit(OpCodes.Localloc);
        if (count is null)
            return;

        il.Emit(OpCodes.Ldloc, count);
        var owner = host.ResolveClrType(node.AllocationType);
        // A span over a type still being emitted cannot enumerate its own constructors.
        var definition = owner.GetGenericTypeDefinition();
        var open = definition.GetConstructor([typeof(void).MakePointerType(), typeof(int)]);
        var constructor = open is null ? null : RuntimeMemberMapping.TryMapConstructor(owner, open);
        il.Emit(OpCodes.Newobj, constructor ?? throw new MissingMethodException(definition.FullName, ".ctor(void*, int)"));
    }
}
