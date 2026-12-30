using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class IndirectAccessEmission
{
    internal static void Load(Generator host, TypeSymbol element)
    {
        var il = host.ILGenerator;
        switch (element.SpecialType)
        {
            case SpecialType.System_SByte:
                il.Emit(OpCodes.Ldind_I1);
                break;
            case SpecialType.System_Byte or SpecialType.System_Boolean:
                il.Emit(OpCodes.Ldind_U1);
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseGraphemeChar:
                il.Emit(OpCodes.Ldobj, host.ResolveClrType(element));
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseUnicodeScalarChar:
                il.Emit(OpCodes.Ldind_U4);
                break;
            case SpecialType.System_Int16:
                il.Emit(OpCodes.Ldind_I2);
                break;
            case SpecialType.System_UInt16 or SpecialType.System_Char:
                il.Emit(OpCodes.Ldind_U2);
                break;
            case SpecialType.System_Int32:
                il.Emit(OpCodes.Ldind_I4);
                break;
            case SpecialType.System_UInt32:
                il.Emit(OpCodes.Ldind_U4);
                break;
            case SpecialType.System_Int64 or SpecialType.System_UInt64:
                il.Emit(OpCodes.Ldind_I8);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Ldind_R4);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Ldind_R8);
                break;
            case SpecialType.System_IntPtr or SpecialType.System_UIntPtr:
                il.Emit(OpCodes.Ldind_I);
                break;
            case var _ when element is not TypeParameterSymbol && (element.IsReferenceType || element.TypeKind == TypeKind.Pointer):
                il.Emit(OpCodes.Ldind_Ref);
                break;
            default:
                il.Emit(OpCodes.Ldobj, host.ResolveClrType(element));
                break;
        }
    }

    internal static void Store(Generator host, TypeSymbol element)
    {
        var il = host.ILGenerator;
        switch (element.SpecialType)
        {
            case SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Boolean:
                il.Emit(OpCodes.Stind_I1);
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseGraphemeChar:
                il.Emit(OpCodes.Stobj, host.ResolveClrType(element));
                break;
            case SpecialType.System_Char when host.Compilation.Options.UseUnicodeScalarChar:
                il.Emit(OpCodes.Stind_I4);
                break;
            case SpecialType.System_Int16 or SpecialType.System_UInt16 or SpecialType.System_Char:
                il.Emit(OpCodes.Stind_I2);
                break;
            case SpecialType.System_Int32 or SpecialType.System_UInt32:
                il.Emit(OpCodes.Stind_I4);
                break;
            case SpecialType.System_Int64 or SpecialType.System_UInt64:
                il.Emit(OpCodes.Stind_I8);
                break;
            case SpecialType.System_Single:
                il.Emit(OpCodes.Stind_R4);
                break;
            case SpecialType.System_Double:
                il.Emit(OpCodes.Stind_R8);
                break;
            case SpecialType.System_IntPtr or SpecialType.System_UIntPtr:
                il.Emit(OpCodes.Stind_I);
                break;
            case var _ when element is TypeParameterSymbol || element.IsValueType:
                il.Emit(OpCodes.Stobj, host.ResolveClrType(element));
                break;
            default:
                il.Emit(OpCodes.Stind_Ref);
                break;
        }
    }
}
