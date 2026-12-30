using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class NumericConversionEmission
{
    internal static void Emit(Generator host, TypeSymbol from, TypeSymbol to, bool isChecked)
    {
        var input = Normalize(from);
        var output = Normalize(to);
        if (input is NullableTypeSymbol || output is NullableTypeSymbol)
            throw new InvalidOperationException("Nullable conversions must be lowered before numeric emission.");

        var il = host.ILGenerator;
        var source = input.SpecialType;
        var target = output.SpecialType;
        if (source == SpecialType.System_Decimal || target == SpecialType.System_Decimal)
        {
            if (source != target)
                il.Emit(OpCodes.Call, DecimalOperators.Resolve(source, target));
            return;
        }

        if (target is SpecialType.System_Single or SpecialType.System_Double)
        {
            // The CLI stack does not distinguish unsigned integers from signed ones.
            if (source is SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_UIntPtr)
                il.Emit(OpCodes.Conv_R_Un);
            il.Emit(target == SpecialType.System_Single ? OpCodes.Conv_R4 : OpCodes.Conv_R8);
            return;
        }

        if (!isChecked && target == SpecialType.System_Char && host.Compilation.Options.UseUnicodeScalarChar)
        {
            // Pass through typed storage so the scalar runtime can validate the value.
            il.Emit(OpCodes.Conv_U4);
            var storage = il.DeclareLocal(host.ResolveClrType(output));
            il.Emit(OpCodes.Stloc, storage);
            il.Emit(OpCodes.Ldloc, storage);
            return;
        }

        il.Emit(isChecked ? CheckedCode(source, target) : UncheckedCode(source, target));
    }

    private static TypeSymbol Normalize(TypeSymbol type)
    {
        var value = type.UnwrapLiteralType() ?? type;
        return value is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType: { } underlying }
            ? underlying : value;
    }

    private static OpCode CheckedCode(SpecialType source, SpecialType target)
    {
        var unsigned = source is SpecialType.System_Byte or SpecialType.System_UInt16 or SpecialType.System_Char
            or SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_UIntPtr;
        return target switch
        {
            SpecialType.System_SByte => unsigned ? OpCodes.Conv_Ovf_I1_Un : OpCodes.Conv_Ovf_I1,
            SpecialType.System_Byte => unsigned ? OpCodes.Conv_Ovf_U1_Un : OpCodes.Conv_Ovf_U1,
            SpecialType.System_Int16 => unsigned ? OpCodes.Conv_Ovf_I2_Un : OpCodes.Conv_Ovf_I2,
            SpecialType.System_UInt16 or SpecialType.System_Char => unsigned ? OpCodes.Conv_Ovf_U2_Un : OpCodes.Conv_Ovf_U2,
            SpecialType.System_Int32 => unsigned ? OpCodes.Conv_Ovf_I4_Un : OpCodes.Conv_Ovf_I4,
            SpecialType.System_UInt32 => unsigned ? OpCodes.Conv_Ovf_U4_Un : OpCodes.Conv_Ovf_U4,
            SpecialType.System_Int64 => unsigned ? OpCodes.Conv_Ovf_I8_Un : OpCodes.Conv_Ovf_I8,
            SpecialType.System_UInt64 => unsigned ? OpCodes.Conv_Ovf_U8_Un : OpCodes.Conv_Ovf_U8,
            SpecialType.System_IntPtr => unsigned ? OpCodes.Conv_Ovf_I_Un : OpCodes.Conv_Ovf_I,
            SpecialType.System_UIntPtr => unsigned ? OpCodes.Conv_Ovf_U_Un : OpCodes.Conv_Ovf_U,
            _ => throw new NotSupportedException($"Unsupported checked numeric target {target}.")
        };
    }

    private static OpCode UncheckedCode(SpecialType source, SpecialType target)
    {
        // Widen using the source signedness before changing storage category.
        return target switch
        {
            SpecialType.System_Int64 when source is SpecialType.System_UInt32 or SpecialType.System_UIntPtr => OpCodes.Conv_U8,
            SpecialType.System_UInt64 when source is SpecialType.System_SByte or SpecialType.System_Int16 or SpecialType.System_Int32 or SpecialType.System_IntPtr => OpCodes.Conv_I8,
            SpecialType.System_IntPtr when source == SpecialType.System_UInt32 => OpCodes.Conv_U,
            SpecialType.System_UIntPtr when source is SpecialType.System_SByte or SpecialType.System_Int16 or SpecialType.System_Int32 => OpCodes.Conv_I,
            SpecialType.System_SByte => OpCodes.Conv_I1,
            SpecialType.System_Byte => OpCodes.Conv_U1,
            SpecialType.System_Int16 => OpCodes.Conv_I2,
            SpecialType.System_UInt16 or SpecialType.System_Char => OpCodes.Conv_U2,
            SpecialType.System_Int32 => OpCodes.Conv_I4,
            SpecialType.System_UInt32 => OpCodes.Conv_U4,
            SpecialType.System_Int64 => OpCodes.Conv_I8,
            SpecialType.System_UInt64 => OpCodes.Conv_U8,
            SpecialType.System_IntPtr => OpCodes.Conv_I,
            SpecialType.System_UIntPtr => OpCodes.Conv_U,
            _ => throw new NotSupportedException($"Unsupported numeric target {target}.")
        };
    }

    // Only host decimal methods are cached. No compilation or emitted type is retained.
    private static class DecimalOperators
    {
        private static readonly Dictionary<(Type Source, Type Target), MethodInfo> Methods = Collect();

        private static Dictionary<(Type Source, Type Target), MethodInfo> Collect()
        {
            var methods = new Dictionary<(Type Source, Type Target), MethodInfo>();
            foreach (var method in typeof(decimal).GetMethods(BindingFlags.Public | BindingFlags.Static))
            {
                if (method.Name is not ("op_Implicit" or "op_Explicit"))
                    continue;

                methods.Add((method.GetParameters()[0].ParameterType, method.ReturnType), method);
            }

            return methods;
        }

        internal static MethodInfo Resolve(SpecialType source, SpecialType target)
            => Methods[(RuntimeType(source), RuntimeType(target))];

        private static Type RuntimeType(SpecialType type) => type switch
        {
            SpecialType.System_SByte => typeof(sbyte),
            SpecialType.System_Byte => typeof(byte),
            SpecialType.System_Int16 => typeof(short),
            SpecialType.System_UInt16 => typeof(ushort),
            SpecialType.System_Char => typeof(char),
            SpecialType.System_Int32 => typeof(int),
            SpecialType.System_UInt32 => typeof(uint),
            SpecialType.System_Int64 => typeof(long),
            SpecialType.System_UInt64 => typeof(ulong),
            SpecialType.System_Single => typeof(float),
            SpecialType.System_Double => typeof(double),
            SpecialType.System_Decimal => typeof(decimal),
            _ => throw new NotSupportedException($"Unsupported decimal conversion type {type}.")
        };
    }
}
