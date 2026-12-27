using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TuplePatternEmission
{
    internal static bool TryMatch(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol input, Generator scope)
    {
        if (pattern.RestIndex >= 0 || input is not NamedTypeSymbol { IsValueType: true } tuple)
            return false;

        var fields = tuple.TupleElements;
        if (fields.IsDefaultOrEmpty || fields.Length != pattern.Elements.Length)
            return false;

        var il = host.ILGenerator;
        var source = il.DeclareLocal(host.ResolveClrType(input));
        il.Emit(OpCodes.Stloc, source);
        var failed = il.DefineLabel();
        var done = il.DefineLabel();
        for (var i = 0; i < fields.Length; i++)
        {
            var element = pattern.Elements[i];
            if (element is BoundDiscardPattern)
                continue;

            Load(host, source, fields[i]);
            host.EmitPatternTestBranchFalse(element, fields[i].Type.UnwrapLiteralType() ?? fields[i].Type, scope, failed);
        }

        PatternCaptureEmission.FromLocal(host, pattern.Designator, source, scope);
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
        return true;
    }

    internal static void Assign(ExpressionGenerator host, BoundPositionalPattern pattern, IILocal source, TypeSymbol input)
    {
        // Imported ValueTuple types can expose elements without a tuple projection.
        if (input.UnwrapLiteralType() is not NamedTypeSymbol tuple)
            return;

        var fields = tuple.TupleElements;
        if (fields.IsDefaultOrEmpty)
            return;

        var count = Math.Min(pattern.Elements.Length, fields.Length);
        for (var i = 0; i < count; i++)
        {
            var element = pattern.Elements[i];
            if (element is null or BoundDiscardPattern)
                continue;

            var type = fields[i].Type.UnwrapLiteralType() ?? fields[i].Type;
            if (type.TypeKind == TypeKind.Error)
                continue;

            Load(host, source, fields[i]);
            if (host.TryEmitDirectPatternStoreFromStack(element, type))
                continue;

            var local = host.ILGenerator.DeclareLocal(host.ResolveClrType(type));
            host.ILGenerator.Emit(OpCodes.Stloc, local);
            host.EmitPatternAssignment(element, local, type);
        }
    }

    private static void Load(ExpressionGenerator host, IILocal source, FieldSymbol member)
    {
        var il = host.ILGenerator;
        il.Emit(OpCodes.Ldloca, source);
        if (member is TupleFieldSymbol { StoragePath.IsDefaultOrEmpty: false } physical)
            foreach (var rest in physical.StoragePath)
                il.Emit(OpCodes.Ldflda, host.GetField(rest));
        il.Emit(OpCodes.Ldfld, host.GetField(member));
    }
}
