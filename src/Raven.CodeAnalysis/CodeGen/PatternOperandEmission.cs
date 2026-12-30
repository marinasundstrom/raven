using System;
using System.Collections.Generic;
using System.Globalization;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternOperandEmission
{
    internal static void Typed(ExpressionGenerator host, object value, TypeSymbol targetType, TypeSymbol sourceType)
    {
        var il = host.ILGenerator;
        var target = Storage(host, targetType);
        switch (target.SpecialType)
        {
            case SpecialType.System_Boolean:
                il.Emit((bool)value ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
                return;

            case SpecialType.System_Char when host.Compilation.Options.UseGraphemeChar:
                LiteralEmission.Grapheme(host, value.ToString()!);
                return;
            case SpecialType.System_Char:
                il.Emit(OpCodes.Ldc_I4, value is System.Text.Rune scalar ? scalar.Value : (int)Convert.ToChar(value));
                return;

            case SpecialType.System_SByte:
                il.Emit(OpCodes.Ldc_I4, (int)Convert.ToSByte(value));
                return;

            case SpecialType.System_Byte:
                il.Emit(OpCodes.Ldc_I4, (int)Convert.ToByte(value));
                return;

            case SpecialType.System_Int16:
                il.Emit(OpCodes.Ldc_I4, (int)Convert.ToInt16(value));
                return;

            case SpecialType.System_UInt16:
                il.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt16(value));
                return;

            case SpecialType.System_Int32:
                il.Emit(OpCodes.Ldc_I4, Convert.ToInt32(value));
                return;

            case SpecialType.System_UInt32:
                unchecked { il.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt32(value)); }
                return;

            case SpecialType.System_Int64:
                il.Emit(OpCodes.Ldc_I8, Convert.ToInt64(value));
                return;

            case SpecialType.System_UInt64:
                unchecked { il.Emit(OpCodes.Ldc_I8, (long)Convert.ToUInt64(value)); }
                return;

            case SpecialType.System_IntPtr:
                il.Emit(OpCodes.Ldc_I8, value is nint signed ? signed.ToInt64() : Convert.ToInt64(value));
                il.Emit(OpCodes.Conv_I);
                return;

            case SpecialType.System_UIntPtr:
                var bits = value is nuint unsigned ? unsigned.ToUInt64() : Convert.ToUInt64(value);
                il.Emit(OpCodes.Ldc_I8, unchecked((long)bits));
                il.Emit(OpCodes.Conv_U);
                return;

            case SpecialType.System_Single:
                il.Emit(OpCodes.Ldc_R4, Convert.ToSingle(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_Double:
                il.Emit(OpCodes.Ldc_R8, Convert.ToDouble(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_String:
                il.Emit(OpCodes.Ldstr, (string)value);
                return;
        }

        // Fallback: boxed constant (caller must compare via Equals)
        Boxed(host, Storage(host, sourceType), value);
    }

    private static TypeSymbol Storage(ExpressionGenerator host, TypeSymbol type)
    {
        if (type is LiteralTypeSymbol literal)
            type = literal.UnderlyingType;
        return type is NamedTypeSymbol { TypeKind: TypeKind.Enum } named
            ? named.EnumUnderlyingType ?? host.Compilation.GetSpecialType(SpecialType.System_Int32)
            : type;
    }

    internal static void Boxed(ExpressionGenerator host, TypeSymbol sourceType, object value)
    {
        var il = host.ILGenerator;
        LiteralEmission.Value(host, value);
        if (value is string)
            return;
        if (value is decimal)
            il.Emit(OpCodes.Box, typeof(decimal));
        else if (value is bool)
            il.Emit(OpCodes.Box, typeof(bool));
        else if (sourceType.IsValueType || value is char or System.Text.Rune)
            il.Emit(OpCodes.Box, host.ResolveClrType(sourceType));
    }

    internal static void CompareCharacters(ExpressionGenerator host, TypeSymbol type)
    {
        var il = host.ILGenerator;
        var clr = Generator.InstantiateType(host.ResolveClrType(type));

        var rightLocal = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, rightLocal); // pop right

        var leftLocal = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, leftLocal); // pop left

        var comparerType = typeof(Comparer<>).MakeGenericType(clr);
        MethodInfo defaultGetter;
        MethodInfo compareMethod;
        try
        {
            defaultGetter = comparerType.GetProperty("Default")!.GetGetMethod()!;
            compareMethod = comparerType.GetMethod("Compare", new[] { clr, clr })!;
        }
        catch (NotSupportedException)
        {
            // Source types are still being emitted. Map definition members rather
            // than reflecting over a TypeBuilderInstantiation.
            var definition = typeof(Comparer<>);
            defaultGetter = TypeBuilder.GetMethod(comparerType, definition.GetProperty("Default")!.GetGetMethod()!);
            compareMethod = TypeBuilder.GetMethod(comparerType, definition.GetMethod("Compare")!);
        }

        il.Emit(OpCodes.Call, defaultGetter);
        il.Emit(OpCodes.Ldloc, leftLocal);
        il.Emit(OpCodes.Ldloc, rightLocal);
        il.Emit(OpCodes.Callvirt, compareMethod); // int
    }
}
