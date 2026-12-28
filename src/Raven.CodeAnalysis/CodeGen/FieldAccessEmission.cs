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

    internal static void Write(ExpressionGenerator host, BoundFieldAssignmentExpression assignment, bool preserveResult)
    {
        var field = assignment.Field;
        var receiver = assignment.Receiver;
        var right = assignment.Right;
        var il = host.ILGenerator;
        var trace = AsyncInvestigationEmission.Label(host, field);
        var result = preserveResult && assignment.Type is { SpecialType: not (SpecialType.System_Unit or SpecialType.System_Void) };
        if (!result && right is BoundDefaultValueExpression && field.Type.IsValueType)
        {
            if (!field.IsStatic)
                EmitOwner(host, receiver, field, alreadyLoaded: false, direct: false);
            ReceiverAddressEmission.EmitFieldAddress(host, field);
            if (trace is not null)
                il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Initobj, host.ResolveClrType(field.Type));
            if (trace is not null)
                AsyncInvestigationEmission.Log(host, trace, "store");
            return;
        }

        IILocal? savedOwner = null;
        IILocal? savedValue = null;
        if (!field.IsStatic)
        {
            var owner = field.ContainingType ?? throw new InvalidOperationException($"Field '{field.Name}' has no owner.");
            var stable = receiver is null or BoundSelfExpression or BoundBaseExpression;
            // A resume label can bypass earlier local stores. Reload self after the value.
            var spill = trace is not null || result || (stable && owner.IsValueType) || BoundNodeFacts.ContainsControlTransfer(right) || CollectionEvaluation.MayEnumerate(right);
            if (!spill || !stable)
            {
                EmitOwner(host, receiver, field, alreadyLoaded: false, direct: false);
                if (spill)
                {
                    // Preserve the actual storage, not a copy of the struct, across RHS branches.
                    var type = host.ResolveClrType(owner);
                    savedOwner = il.DeclareLocal(owner.IsValueType ? type.MakeByRefType() : type);
                    il.Emit(OpCodes.Stloc, savedOwner);
                }
            }

            if (spill)
                savedValue = il.DeclareLocal(host.ResolveClrType(field.Type));
        }

        host.EmitRequiredValue(right);
        if (right.Type is { } source && ValueConversionEmission.ShouldBoxForReferenceTarget(source, field.Type))
            il.Emit(OpCodes.Box, host.ResolveClrType(source));
        if (field.Type.SpecialType == SpecialType.System_Byte && UnionFieldUtilities.IsTagFieldName(field.Name))
            il.Emit(OpCodes.Conv_U1);

        if (savedValue is not null)
        {
            il.Emit(OpCodes.Stloc, savedValue);
            if (savedOwner is not null)
                il.Emit(OpCodes.Ldloc, savedOwner);
            else
                EmitOwner(host, receiver, field, alreadyLoaded: false, direct: false);
            // The kickoff method can be static. Preserve the actual machine for the trace.
            if (trace is not null)
                il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Ldloc, savedValue);
        }
        else if (result)
        {
            il.Emit(OpCodes.Dup);
        }

        var info = host.GetField(field);
        il.Emit(field.IsStatic ? OpCodes.Stsfld : OpCodes.Stfld, info);
        if (trace is not null)
        {
            il.Emit(OpCodes.Ldflda, info);
            AsyncInvestigationEmission.Log(host, trace, "store");
        }
        if (result && savedValue is not null)
            il.Emit(OpCodes.Ldloc, savedValue);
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
        if (direct && AsyncInvestigationEmission.Label(host, field) is { } label)
        {
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Ldflda, info);
            AsyncInvestigationEmission.Log(host, label, "load");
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
