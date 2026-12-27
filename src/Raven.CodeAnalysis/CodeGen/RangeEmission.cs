using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

// Each output resolves System.Index and System.Range in its own metadata context.
internal sealed class RangeEmission
{
    private ConstructorInfo? _indexConstructor;
    private MethodInfo? _value;
    private ConstructorInfo? _rangeConstructor;
    private MethodInfo? _all;
    private MethodInfo? _startAt;
    private MethodInfo? _endAt;

    internal void EmitIndex(ExpressionGenerator host, BoundIndexExpression index, bool inclusive = false)
    {
        if (index.Type.TypeKind == TypeKind.Error)
        {
            host.EmitDefaultValue(index.Type);
            return;
        }

        host.EmitExpression(index.Value);
        var il = host.ILGenerator;
        var constructor = _indexConstructor ??= FindIndexConstructor(host, (NamedTypeSymbol)index.Type);
        var direction = index.IsFromEnd ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0;
        il.Emit(direction);
        il.Emit(OpCodes.Newobj, constructor);
        if (!inclusive)
            return;

        // Validate the original distance before adjusting the inclusive end.
        var type = host.ResolveClrType(index.Type);
        var local = il.DeclareLocal(type);
        il.Emit(OpCodes.Stloc, local);
        il.Emit(OpCodes.Ldloca, local);
        il.Emit(OpCodes.Call, _value ??= type.GetProperty(nameof(Index.Value))?.GetMethod
            ?? throw new InvalidOperationException("Missing System.Index.Value getter."));
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(index.IsFromEnd ? OpCodes.Sub_Ovf : OpCodes.Add_Ovf);
        il.Emit(direction);
        il.Emit(OpCodes.Newobj, constructor);
    }

    private static ConstructorInfo FindIndexConstructor(Generator host, NamedTypeSymbol type)
    {
        foreach (var method in type.Constructors)
        {
            if (!method.IsStatic && method.Parameters is
                [{ Type.SpecialType: SpecialType.System_Int32 }, { Type.SpecialType: SpecialType.System_Boolean }])
                return host.GetConstructorInfo(method);
        }

        throw new InvalidOperationException("Missing System.Index constructor.");
    }

    internal void EmitRange(ExpressionGenerator host, BoundRangeExpression range)
    {
        if (range.Type.TypeKind == TypeKind.Error)
        {
            host.EmitDefaultValue(range.Type);
            return;
        }

        var il = host.ILGenerator;
        if (range.Left is { } start)
        {
            EmitIndex(host, start);
            if (range.Right is { } end)
            {
                EmitIndex(host, end, !range.IsUpperExclusive);
                il.Emit(OpCodes.Newobj, _rangeConstructor ??= host.ResolveClrType(range.Type)
                    .GetConstructor([host.ResolveClrType(start.Type), host.ResolveClrType(end.Type)])
                    ?? throw new InvalidOperationException("Missing System.Range constructor."));
            }
            else
            {
                il.Emit(OpCodes.Call, _startAt ??= FindFactory(host, range, start, nameof(Range.StartAt)));
            }
        }
        else if (range.Right is { } upper)
        {
            EmitIndex(host, upper, !range.IsUpperExclusive);
            il.Emit(OpCodes.Call, _endAt ??= FindFactory(host, range, upper, nameof(Range.EndAt)));
        }
        else
        {
            il.Emit(OpCodes.Call, _all ??= host.ResolveClrType(range.Type)
                .GetProperty(nameof(Range.All), BindingFlags.Public | BindingFlags.Static)?.GetMethod
                ?? throw new InvalidOperationException("Missing System.Range.All getter."));
        }
    }

    private static MethodInfo FindFactory(Generator host, BoundRangeExpression range, BoundIndexExpression endpoint, string name)
        => host.ResolveClrType(range.Type).GetMethod(name, BindingFlags.Public | BindingFlags.Static,
            binder: null, [host.ResolveClrType(endpoint.Type)], modifiers: null)
            ?? throw new InvalidOperationException($"Missing System.Range.{name} method.");
}
