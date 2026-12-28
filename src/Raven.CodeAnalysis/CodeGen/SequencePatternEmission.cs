using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct SequencePatternEmission(ExpressionGenerator host, IILocal receiver, IILocal length,
    TypeSymbol element, MethodInfo? indexer, bool byAddress, bool text)
{
    private static readonly MethodInfo StringLength = typeof(string).GetMethod("get_Length")!;
    private static readonly MethodInfo StringItem = typeof(string).GetMethod("get_Chars")!;
    private static readonly MethodInfo Substring = typeof(string).GetMethod("Substring", [typeof(int), typeof(int)])!;
    private static readonly MethodInfo Copy = typeof(Array).GetMethod("Copy",
        [typeof(Array), typeof(int), typeof(Array), typeof(int), typeof(int)])!;

    internal static bool TryMatch(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol input, Generator scope)
        => TryEmit(host, pattern, input, scope, null);

    internal static bool TryAssign(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol input, IILocal source)
        => TryEmit(host, pattern, input.UnwrapLiteralType() ?? input, host, source);

    private static bool TryEmit(ExpressionGenerator host, BoundPositionalPattern pattern, TypeSymbol subject,
        Generator scope, IILocal? source)
    {
        var recover = source is null && subject.SpecialType == SpecialType.System_Object &&
            pattern.Type.TypeKind != TypeKind.Error && pattern.Type.SpecialType != SpecialType.System_Object;
        var input = recover ? pattern.Type : subject;
        var text = input.SpecialType == SpecialType.System_String;
        TypeSymbol element;
        TypeSymbol receiverType = input;
        MethodInfo? count = null;
        MethodInfo? indexer = null;
        if (text)
        {
            element = host.Compilation.GetSpecialType(SpecialType.System_Char);
            count = StringLength;
            indexer = StringItem;
        }
        else if (input is ArrayTypeSymbol array)
            element = array.ElementType;
        else if (SequenceCollectionMembers.Resolve(input) is { } access)
        {
            element = access.ElementType;
            receiverType = access.ReceiverType;
            count = host.GetMethodInfo(access.LengthGetter);
            indexer = host.GetMethodInfo(access.IndexerGetter);
        }
        else
            return false;

        var il = host.ILGenerator;
        var failed = source is null ? il.DefineLabel() : null;
        IILocal original;
        if (recover)
            original = PatternReceiverEmission.Prepare(host, subject, input, failed!, false, out _);
        else if (source is null)
        {
            original = il.DeclareLocal(host.ResolveClrType(input));
            il.Emit(OpCodes.Stloc, original);
        }
        else
            original = source;

        var receiver = original;
        var byAddress = receiverType.IsValueType;
        if (input.IsValueType && !byAddress)
        {
            // Box once for an interface indexer, retaining the original for whole captures.
            receiver = il.DeclareLocal(host.ResolveClrType(receiverType));
            il.Emit(OpCodes.Ldloc, original);
            il.Emit(OpCodes.Box, host.ResolveClrType(input));
            il.Emit(OpCodes.Stloc, receiver);
        }

        if (!recover && failed is not null && !byAddress)
        {
            il.Emit(OpCodes.Ldloc, receiver);
            il.Emit(OpCodes.Brfalse, failed);
        }

        var length = il.DeclareLocal(typeof(int));
        il.Emit(byAddress ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
        if (count is null)
        {
            il.Emit(OpCodes.Ldlen);
            il.Emit(OpCodes.Conv_I4);
        }
        else
            il.Emit(byAddress ? OpCodes.Call : OpCodes.Callvirt, count);
        il.Emit(OpCodes.Stloc, length);

        var emission = new SequencePatternEmission(host, receiver, length, element, indexer, byAddress, text);
        emission.Elements(pattern, scope, failed);
        if (failed is not null)
        {
            var done = il.DefineLabel();
            PatternCaptureEmission.FromLocal(host, pattern.Designator, original, scope);
            il.Emit(OpCodes.Ldc_I4_1);
            il.Emit(OpCodes.Br, done);
            il.MarkLabel(failed);
            il.Emit(OpCodes.Ldc_I4_0);
            il.MarkLabel(done);
        }
        return true;
    }

    private void Elements(BoundPositionalPattern pattern, Generator scope, ILLabel? failed)
    {
        var il = host.ILGenerator;
        var required = 0;
        foreach (var width in pattern.ElementWidths)
            if (width > 0)
                required += width;

        if (failed is not null)
        {
            il.Emit(OpCodes.Ldloc, length);
            il.Emit(OpCodes.Ldc_I4, required);
            il.Emit(pattern.RestIndex < 0 ? OpCodes.Bne_Un : OpCodes.Blt, failed);
        }

        var offset = 0;
        TypeSymbol? sliceType = null;
        for (var i = 0; i < pattern.Elements.Length; i++)
        {
            var part = pattern.Elements[i];
            var width = pattern.ElementWidths[i];
            var suffix = pattern.RestIndex >= 0 && i > pattern.RestIndex;
            var position = suffix ? required - offset : offset;
            if (width > 0)
                offset += width;
            if (part is null or BoundDiscardPattern)
                continue;

            if (pattern.ElementKinds[i] == BoundPositionalPattern.SequenceElementKind.Single)
            {
                LoadItem(position, suffix, null);
                if (failed is not null)
                    host.EmitPatternTestBranchFalse(part, element, scope, failed);
                else if (!host.TryEmitDirectPatternStoreFromStack(part, element))
                {
                    var item = il.DeclareLocal(host.ResolveClrType(element));
                    il.Emit(OpCodes.Stloc, item);
                    host.EmitPatternAssignment(part, item, element);
                }
                continue;
            }

            sliceType ??= text ? host.Compilation.GetSpecialType(SpecialType.System_String)
                : host.Compilation.CreateArrayTypeSymbol(element);
            var slice = Slice(sliceType, position, suffix, width, required);
            var target = text ? sliceType : SequenceConversionEmission.InputType(part, sliceType);
            var value = text ? slice : SequenceConversionEmission.Materialize(host, slice, sliceType, target);
            if (failed is not null)
            {
                il.Emit(OpCodes.Ldloc, value);
                host.EmitPatternTestBranchFalse(part, target, scope, failed);
            }
            else
                host.EmitPatternAssignment(part, value, target);
        }
    }

    private void Position(int position, bool suffix)
    {
        var il = host.ILGenerator;
        if (suffix)
            il.Emit(OpCodes.Ldloc, length);
        il.Emit(OpCodes.Ldc_I4, position);
        if (suffix)
            il.Emit(OpCodes.Sub);
    }

    private void LoadItem(int position, bool suffix, IILocal? displacement)
    {
        var il = host.ILGenerator;
        il.Emit(byAddress ? OpCodes.Ldloca : OpCodes.Ldloc, receiver);
        Position(position, suffix);
        if (displacement is not null)
        {
            il.Emit(OpCodes.Ldloc, displacement);
            il.Emit(OpCodes.Add);
        }
        if (indexer is null)
            ArrayAccessEmission.Load(host, element);
        else
            il.Emit(byAddress ? OpCodes.Call : OpCodes.Callvirt, indexer);
    }

    private IILocal Slice(TypeSymbol type, int position, bool suffix, int width, int required)
    {
        var il = host.ILGenerator;
        var result = il.DeclareLocal(host.ResolveClrType(type));
        if (text)
        {
            il.Emit(OpCodes.Ldloc, receiver);
            Position(position, suffix);
        }
        if (width < 0)
        {
            il.Emit(OpCodes.Ldloc, length);
            il.Emit(OpCodes.Ldc_I4, required);
            il.Emit(OpCodes.Sub);
        }
        else
            il.Emit(OpCodes.Ldc_I4, width);

        if (text)
        {
            il.Emit(OpCodes.Callvirt, Substring);
            il.Emit(OpCodes.Stloc, result);
            return result;
        }

        var size = il.DeclareLocal(typeof(int));
        il.Emit(OpCodes.Dup);
        il.Emit(OpCodes.Stloc, size);
        il.Emit(OpCodes.Newarr, host.ResolveClrType(element));
        il.Emit(OpCodes.Stloc, result);
        if (indexer is null)
        {
            il.Emit(OpCodes.Ldloc, receiver);
            Position(position, suffix);
            il.Emit(OpCodes.Ldloc, result);
            il.Emit(OpCodes.Ldc_I4_0);
            il.Emit(OpCodes.Ldloc, size);
            il.Emit(OpCodes.Call, Copy);
            return result;
        }

        var cursor = il.DeclareLocal(typeof(int));
        var loop = il.DefineLabel();
        var done = il.DefineLabel();
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Stloc, cursor);
        il.MarkLabel(loop);
        il.Emit(OpCodes.Ldloc, cursor);
        il.Emit(OpCodes.Ldloc, size);
        il.Emit(OpCodes.Bge, done);
        il.Emit(OpCodes.Ldloc, result);
        il.Emit(OpCodes.Ldloc, cursor);
        LoadItem(position, suffix, cursor);
        ArrayAccessEmission.Store(host, element);
        il.Emit(OpCodes.Ldloc, cursor);
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Add);
        il.Emit(OpCodes.Stloc, cursor);
        il.Emit(OpCodes.Br, loop);
        il.MarkLabel(done);
        return result;
    }
}
