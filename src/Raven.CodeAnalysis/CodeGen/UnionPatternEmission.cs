using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnionPatternEmission
{
    internal static MethodInfo ResolveCase(Generator host, BoundCasePattern pattern, out Type carrier, out Type payload)
    {
        var symbol = pattern.TryGetMethod;
        var method = host.GetMethodInfo(symbol);
        if (host.MethodGenerator.TypeGenerator.CodeGen.UsesTargetMetadata)
        {
            // Metadata call proxies supply operands, not guest storage types.
            carrier = Generator.InstantiateType(host.ResolveClrType(symbol.ContainingType!));
            payload = Generator.InstantiateType(host.ResolveClrType(symbol.Parameters[0].GetByRefElementType()));
            return method;
        }

        carrier = method.DeclaringType ?? Generator.InstantiateType(host.ResolveClrType(pattern.CaseSymbol.Union));
        payload = RuntimeCarrierProjection.TryGetOutLocalElementType(method, carrier)
            ?? Generator.InstantiateType(host.ResolveClrType(pattern.CaseSymbol));
        return method;
    }

    internal static void EmitMember(ExpressionGenerator host, BoundUnionMemberPattern pattern,
        TypeSymbol inputType, Generator scope, IILocal? existingLocal)
    {
        var il = host.ILGenerator;
        var carrier = Generator.InstantiateType(host.ResolveClrType(pattern.UnionType));
        var method = RuntimeCarrierProjection.CloseMethod(carrier, host.GetMethodInfo(pattern.TryGetMethod));
        var projected = host.MethodGenerator.TypeGenerator.CodeGen.UsesTargetMetadata
            ? null
            : RuntimeCarrierProjection.TryGetOutLocalElementType(method);
        var payload = projected ?? Generator.InstantiateType(host.ResolveClrType(pattern.MemberType));
        var isStruct = carrier.IsValueType;
        var failed = il.DefineLabel();
        var done = il.DefineLabel();

        if (isStruct && inputType.TypeKind != TypeKind.Error &&
            ExpressionGenerator.ClrTypesMatch(Generator.InstantiateType(host.ResolveClrType(inputType)), carrier))
        {
            var receiver = existingLocal ?? il.DeclareLocal(carrier);
            if (existingLocal is null)
                il.Emit(OpCodes.Stloc, receiver);
            else
                il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldloca, receiver);
        }
        else
        {
            if (inputType.TypeKind != TypeKind.Error && ExpressionGenerator.RequiresValueTypeHandling(inputType))
                il.Emit(OpCodes.Box, host.ResolveClrType(inputType));

            var present = il.DefineLabel();
            il.Emit(OpCodes.Isinst, carrier);
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Brtrue, present);
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Br, failed);
            il.MarkLabel(present);

            // A reference receiver is already on the stack. A boxed struct needs
            // its own typed copy, since the input local can have wider storage.
            if (isStruct)
            {
                var copy = il.DeclareLocal(carrier);
                il.Emit(OpCodes.Unbox_Any, carrier);
                il.Emit(OpCodes.Stloc, copy);
                il.Emit(OpCodes.Ldloca, copy);
            }
        }

        var value = il.DeclareLocal(payload);
        il.Emit(OpCodes.Ldloca, value);
        il.Emit(isStruct ? OpCodes.Call : OpCodes.Callvirt, method);
        il.Emit(OpCodes.Brfalse, failed);
        il.Emit(OpCodes.Ldloc, value);
        host.EmitPatternTestBranchFalse(pattern.Pattern, pattern.MemberType, scope, failed, value);
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }
}
