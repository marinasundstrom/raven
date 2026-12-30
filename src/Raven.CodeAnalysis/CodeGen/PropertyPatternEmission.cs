using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PropertyPatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundPropertyPattern pattern, TypeSymbol input,
        Generator scope, ILLabel? failure)
    {
        var il = host.ILGenerator;
        var failed = failure ?? il.DefineLabel();
        var type = pattern.ReceiverType;
        var preserve = !pattern.Properties.IsEmpty && pattern.Designator is not null and not BoundDiscardDesignator;
        var receiver = PatternReceiverEmission.Prepare(host, input, type, failed, preserve, out var capture);

        foreach (var item in pattern.Properties)
        {
            if (!Read(host, type, receiver, item.Member))
            {
                il.Emit(OpCodes.Br, failed);
                break;
            }
            host.EmitPattern(item.Pattern, item.Type, scope);
            il.Emit(OpCodes.Brfalse, failed);
        }

        if (pattern.Designator is not null)
            PatternCaptureEmission.FromLocal(host, pattern.Designator, capture, scope);
        if (failure is not null)
            return;

        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    internal static void Assign(ExpressionGenerator host, BoundPropertyPattern pattern, IILocal source, TypeSymbol input)
    {
        var il = host.ILGenerator;
        var type = pattern.ReceiverType;
        var receiver = il.DeclareLocal(host.ResolveClrType(type));
        il.Emit(OpCodes.Ldloc, source);
        host.EmitConversion(input, type, host.Compilation.ClassifyConversion(input, type));
        il.Emit(OpCodes.Stloc, receiver);
        if (pattern.Designator is not null)
            PatternCaptureEmission.FromLocal(host, pattern.Designator, receiver, host);

        foreach (var item in pattern.Properties)
        {
            if (!Read(host, type, receiver, item.Member))
                throw new InvalidOperationException("Property deconstruction requires a readable property or field.");

            if (item.Pattern is BoundDiscardPattern)
            {
                il.Emit(OpCodes.Pop);
                continue;
            }

            var value = il.DeclareLocal(host.ResolveClrType(item.Type));
            il.Emit(OpCodes.Stloc, value);
            host.EmitPatternAssignment(item.Pattern, value, item.Type);
        }
    }

    private static bool Read(ExpressionGenerator host, TypeSymbol type, IILocal receiver, Symbol member)
    {
        var il = host.ILGenerator;
        var parameter = type is TypeParameterSymbol;
        il.Emit(type.IsValueType || parameter ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
        switch (member)
        {
            case PropertySymbol { ContainingType.SpecialType: SpecialType.System_Array, Name: "Length" } when type is ArrayTypeSymbol:
                il.Emit(OpCodes.Ldlen);
                il.Emit(OpCodes.Conv_I4);
                break;
            case PropertySymbol { GetMethod: { } getter }:
                if (parameter)
                    il.Emit(OpCodes.Constrained, host.ResolveClrType(type));
                il.Emit(type.IsValueType && !parameter ? OpCodes.Call : OpCodes.Callvirt, host.GetMethodInfo(getter));
                break;
            case FieldSymbol field:
                il.Emit(OpCodes.Ldfld, host.GetField(field));
                break;
            default:
                il.Emit(OpCodes.Pop);
                return false;
        }
        return true;
    }
}
