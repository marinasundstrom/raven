using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class FieldAccessEmission
{
    internal static EmitInfo Read(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol field)
    {
        Load(host, receiver, field, alreadyLoaded: false, direct: true);
        return EmitInfo.ForValue(field);
    }

    internal static void ReadMember(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol field,
        bool alreadyLoaded, bool discard)
    {
        Load(host, receiver, field, alreadyLoaded, direct: false);
        if (discard)
            host.ILGenerator.Emit(OpCodes.Pop);
    }

    private static void Load(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol field,
        bool alreadyLoaded, bool direct)
    {
        if (field.IsConst)
        {
            LiteralEmission.Value(host, field.GetConstantValue());
            return;
        }

        if (!field.IsStatic)
            EmitOwner(host, receiver, field, alreadyLoaded, direct);

        var il = host.ILGenerator;
        var info = host.GetField(field);
        if (direct && host.TryGetAsyncInvestigationFieldLabel(field, out var label))
        {
            if (!field.IsStatic)
                il.Emit(OpCodes.Dup);
            il.Emit(field.IsStatic ? OpCodes.Ldsflda : OpCodes.Ldflda, info);
            host.EmitAsyncInvestigationLoad(label);
        }

        il.Emit(field.IsStatic ? OpCodes.Ldsfld : OpCodes.Ldfld, info);
    }

    private static void EmitOwner(ExpressionGenerator host, BoundExpression? receiver, FieldSymbol field,
        bool alreadyLoaded, bool direct)
    {
        var owner = field.ContainingType;
        if (!alreadyLoaded && owner is not null &&
            TryLoadCapturedOwner(host, receiver, owner, direct))
            return;

        if (owner?.IsValueType != true)
        {
            ReceiverAddressEmission.EmitReferenceOwner(host, receiver, field, alreadyLoaded);
            return;
        }

        if (!alreadyLoaded)
        {
            if (ReceiverAddressEmission.TryEmit(host, receiver))
                return;
            host.EmitPreservedValue(receiver ?? throw new InvalidOperationException($"Field '{field.Name}' requires a receiver."));
        }

        ReceiverAddressEmission.SpillValue(host, receiver?.Type, owner);
    }

    private static bool TryLoadCapturedOwner(ExpressionGenerator host, BoundExpression? receiver, TypeSymbol owner, bool direct)
    {
        var generator = host.MethodGenerator;
        var machine = (direct ? generator.TypeGenerator.TypeSymbol : host.MethodSymbol.ContainingType)
            as SynthesizedAsyncStateMachineTypeSymbol;
        if (machine is null && (direct || receiver is not BoundSelfExpression || generator.LambdaClosure is null))
            return false;

        // A derived instance can access a base field without being a captured receiver.
        var frame = owner.Name.StartsWith("<>c__DisplayClass", StringComparison.Ordinal);
        if (!frame && (!direct || receiver is not (null or BoundSelfExpression)))
            return false;
        if (SymbolEqualityComparer.Default.Equals(receiver?.Type, owner))
            return false;

        if (machine?.GetConstructedMembers(machine.AsyncMethod).ThisField is { } storage &&
            (frame || SymbolEqualityComparer.Default.Equals(storage.Type, owner)))
        {
            host.ILGenerator.Emit(OpCodes.Ldarg_0);
            host.ILGenerator.Emit(OpCodes.Ldfld, host.GetField(storage));
            if (owner.IsValueType)
                ReceiverAddressEmission.SpillValue(host, owner);
            return true;
        }

        if (!direct && frame && receiver is BoundSelfExpression && generator.LambdaClosure is not null)
        {
            host.MethodBodyGenerator.EmitLoadClosure();
            return true;
        }

        return false;
    }
}
