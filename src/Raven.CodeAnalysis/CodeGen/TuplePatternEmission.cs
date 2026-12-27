using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TuplePatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol input,
        Generator scope, ILLabel? failure)
    {
        var il = host.ILGenerator;
        if (pattern.RestIndex >= 0)
        {
            il.Emit(OpCodes.Pop);
            if (failure is null)
                il.Emit(OpCodes.Ldc_I4_0);
            else
                il.Emit(OpCodes.Br, failure);
            return;
        }

        var failed = failure ?? il.DefineLabel();
        if (!pattern.IsSequence && input is NamedTypeSymbol { IsValueType: true } tuple &&
            tuple.TupleElements is { IsDefaultOrEmpty: false } fields && fields.Length == pattern.Elements.Length)
        {
            var source = il.DeclareLocal(host.ResolveClrType(input));
            il.Emit(OpCodes.Stloc, source);
            for (var i = 0; i < fields.Length; i++)
            {
                var element = pattern.Elements[i];
                if (element is BoundDiscardPattern)
                    continue;

                var member = fields[i];
                Load(host, source, member);
                host.EmitPatternTestBranchFalse(element, member.Type.UnwrapLiteralType() ?? member.Type, scope, failed);
            }

            PatternCaptureEmission.FromLocal(host, pattern.Designator, source, scope);
        }
        else
            MatchRuntime(host, pattern, input, scope, failed);

        if (failure is not null)
            return;

        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    private static void MatchRuntime(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol input,
        Generator scope, ILLabel failed)
    {
        var contract = host.Compilation.DotNetHostRuntime.ResolveRuntimeType("System.Runtime.CompilerServices.ITuple")
            ?? throw new InvalidOperationException("Unable to resolve runtime type for System.Runtime.CompilerServices.ITuple.");
        var length = contract.GetProperty("Length")?.GetMethod
            ?? throw new NotSupportedException("Missing ITuple.Length.");
        var item = contract.GetProperty("Item")?.GetMethod
            ?? throw new NotSupportedException("Missing ITuple indexer.");

        var il = host.ILGenerator;
        IILocal? original = null;
        if (pattern.Designator is not null and not BoundDiscardDesignator && input.TypeKind != TypeKind.Error)
        {
            original = il.DeclareLocal(host.ResolveClrType(input));
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Stloc, original);
        }

        if (ExpressionGenerator.RequiresValueTypeHandling(input) && input.TypeKind != TypeKind.Error)
            il.Emit(OpCodes.Box, host.ResolveClrType(input));
        var receiver = il.DeclareLocal(contract);
        il.Emit(OpCodes.Isinst, contract);
        il.Emit(OpCodes.Stloc, receiver);
        il.Emit(OpCodes.Ldloc, receiver);
        il.Emit(OpCodes.Brfalse, failed);
        il.Emit(OpCodes.Ldloc, receiver);
        il.Emit(OpCodes.Callvirt, length);
        il.Emit(OpCodes.Ldc_I4, pattern.Elements.Length);
        il.Emit(OpCodes.Bne_Un, failed);

        var objectType = host.Compilation.GetSpecialType(SpecialType.System_Object);
        for (var i = 0; i < pattern.Elements.Length; i++)
        {
            var element = pattern.Elements[i];
            if (element is BoundDiscardPattern)
                continue;

            il.Emit(OpCodes.Ldloc, receiver);
            il.Emit(OpCodes.Ldc_I4, i);
            il.Emit(OpCodes.Callvirt, item);
            host.EmitPatternTestBranchFalse(element, objectType, scope, failed);
        }

        if (original is not null)
            PatternCaptureEmission.FromLocal(host, pattern.Designator, original, scope);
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
