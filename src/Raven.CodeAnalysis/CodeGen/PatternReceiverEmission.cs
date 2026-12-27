using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternReceiverEmission
{
    internal static IILocal Prepare(ExpressionGenerator host, TypeSymbol input, TypeSymbol type,
        ILLabel failed, bool preserve, out IILocal capture)
    {
        var il = host.ILGenerator;
        var actual = host.ResolveClrType(input);
        var target = host.ResolveClrType(type);
        var exact = ExpressionGenerator.ClrTypesMatch(actual, target);
        if (!exact)
        {
            if (ExpressionGenerator.RequiresValueTypeHandling(input))
                il.Emit(OpCodes.Box, actual);
            il.Emit(OpCodes.Isinst, target);
        }

        if (!exact || !actual.IsValueType)
        {
            var present = il.DefineLabel();
            il.Emit(OpCodes.Dup);
            if (exact && actual.IsGenericParameter)
                il.Emit(OpCodes.Box, actual);
            il.Emit(OpCodes.Brtrue, present);
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Br, failed);
            il.MarkLabel(present);
            if (!exact && (target.IsValueType || target.IsGenericParameter))
                il.Emit(OpCodes.Unbox_Any, target);
        }

        var receiver = il.DeclareLocal(target);
        il.Emit(OpCodes.Stloc, receiver);
        capture = receiver;
        // Getters and Deconstruct may mutate a struct. Capture the original on success.
        if (preserve && ExpressionGenerator.RequiresValueTypeHandling(type))
        {
            capture = il.DeclareLocal(target);
            il.Emit(OpCodes.Ldloc, receiver);
            il.Emit(OpCodes.Stloc, capture);
        }

        return receiver;
    }
}
