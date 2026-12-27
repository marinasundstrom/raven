using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DictionaryPatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundDictionaryPattern pattern, TypeSymbol input,
        Generator scope, ILLabel? failure)
    {
        var il = host.ILGenerator;
        var failed = failure ?? il.DefineLabel();
        // Keep the original value separate even if a mutable struct changes during lookup.
        IILocal? original = null;
        if (pattern.Designator is not null and not BoundDiscardDesignator)
        {
            original = il.DeclareLocal(host.ResolveClrType(input));
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Stloc, original);
        }

        Entries(host, pattern, input, scope, failed);
        if (original is not null)
            PatternCaptureEmission.FromLocal(host, pattern.Designator, original, scope);

        if (failure is not null)
            return;

        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    internal static void Assign(ExpressionGenerator host, BoundDictionaryPattern pattern, IILocal source, TypeSymbol input)
    {
        var type = input.UnwrapLiteralType() ?? input;
        if (type.TypeKind == TypeKind.Error)
            return;

        host.ILGenerator.Emit(OpCodes.Ldloc, source);
        Entries(host, pattern, type, host, null);
    }

    private static void Entries(ExpressionGenerator host, BoundDictionaryPattern pattern, TypeSymbol input,
        Generator scope, ILLabel? failed)
    {
        var il = host.ILGenerator;
        var clr = host.ResolveClrType(input);
        var address = input.IsValueType && input.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType;
        var receiverType = address ? clr : host.ResolveClrType(pattern.ReceiverType);
        var receiver = il.DeclareLocal(receiverType);
        if (!address && clr != receiverType)
        {
            if (ExpressionGenerator.RequiresValueTypeHandling(input))
                il.Emit(OpCodes.Box, clr);
            il.Emit(OpCodes.Castclass, receiverType);
        }
        il.Emit(OpCodes.Stloc, receiver);
        if (!address && failed is ILLabel missing)
        {
            il.Emit(OpCodes.Ldloc, receiver);
            il.Emit(OpCodes.Brfalse, missing);
        }

        if (pattern.Entries.IsEmpty)
            return;

        var method = host.GetMethodInfo(Lookup(pattern.ReceiverType, failed is not null));
        var value = il.DeclareLocal(host.ResolveClrType(pattern.ValueType));
        foreach (var entry in pattern.Entries)
        {
            il.Emit(address ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
            host.EmitExpression(entry.Key);
            if (failed is not null)
                il.Emit(OpCodes.Ldloca, value);
            if (address)
                il.Emit(OpCodes.Constrained, clr);
            il.Emit(OpCodes.Callvirt, method);

            if (failed is ILLabel failure)
            {
                il.Emit(OpCodes.Brfalse, failure);
                il.Emit(OpCodes.Ldloc, value);
                host.EmitPattern(entry.Pattern, pattern.ValueType, scope);
                il.Emit(OpCodes.Brfalse, failure);
            }
            else
            {
                il.Emit(OpCodes.Stloc, value);
                host.EmitPatternAssignment(entry.Pattern, value, pattern.ValueType);
            }
        }
    }

    private static MethodSymbol Lookup(TypeSymbol receiver, bool matching)
    {
        var name = matching ? "TryGetValue" : "Item";
        foreach (var member in receiver.GetMembers(name))
        {
            if (matching && member is MethodSymbol { IsStatic: false } method &&
                method.Parameters.Length == 2 && method.Parameters[1].RefKind == RefKind.Out)
                return method;

            if (!matching && member is PropertySymbol { GetMethod: { } getter } property && property.Parameters.Length == 1)
                return getter;
        }

        throw new InvalidOperationException($"Missing dictionary member '{name}' on '{receiver}'.");
    }
}
