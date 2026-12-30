using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal static class LinearConstants
{
    internal static bool TryField(FieldSymbol member, EmissionCapabilities? target, LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (!member.IsConst)
            return false;
        var type = member.Type;
        if (type.TypeKind == TypeKind.Enum)
        {
            if (target?.Allows(EmissionDeclarationKind.Enum) != true || member.GetConstantValue() is not int number)
                return false;
            builder.Emit(LinearInstructionKind.Constant, syntax, number);
            builder.Add(new(LinearInstructionKind.EnumFromInt32, syntax, Type: type));
            return true;
        }
        switch (type.SpecialType)
        {
            case SpecialType.System_Int32 when member.GetConstantValue() is int number:
                builder.Emit(LinearInstructionKind.Constant, syntax, number);
                break;
            case SpecialType.System_Single when member.GetConstantValue() is float number:
                SingleValue(builder, syntax, number);
                break;
            case SpecialType.System_Double when member.GetConstantValue() is double number:
                DoubleValue(builder, syntax, number);
                break;
            default:
                return false;
        }
        return true;
    }

    private static void SingleValue(LinearBodyBuilder builder, SyntaxNode syntax, float number) =>
        builder.Add(new(LinearInstructionKind.ConstantSingle, syntax, Integer: BitConverter.SingleToInt32Bits(number)));

    private static void DoubleValue(LinearBodyBuilder builder, SyntaxNode syntax, double number) =>
        builder.Add(new(LinearInstructionKind.ConstantDouble, syntax, Long: BitConverter.DoubleToInt64Bits(number)));

    internal static bool TryScalar(object? value, TypeSymbol? type, EmissionCapabilities? target,
        LinearBodyBuilder builder, SyntaxNode syntax)
    {
        switch (value)
        {
            case string item:
                builder.Emit(LinearInstructionKind.String, syntax, text: item);
                break;
            case bool item:
                builder.Emit(LinearInstructionKind.Boolean, syntax, item ? 1 : 0);
                break;
            case float item:
                SingleValue(builder, syntax, item);
                break;
            case double item:
                DoubleValue(builder, syntax, item);
                break;
            case nint item:
                builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: (long)item));
                builder.Emit(LinearInstructionKind.ConvertNativeInt, syntax);
                break;
            case nuint item:
                builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: unchecked((long)(ulong)item)));
                builder.Emit(LinearInstructionKind.ConvertNativeUInt, syntax);
                break;
            case long item:
                builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: item));
                break;
            case ulong item:
                builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: unchecked((long)item)));
                break;
            case uint item:
                builder.Emit(LinearInstructionKind.Constant, syntax, unchecked((int)item));
                break;
            case sbyte item:
                builder.Emit(LinearInstructionKind.Constant, syntax, item);
                break;
            case short item:
                builder.Emit(LinearInstructionKind.Constant, syntax, item);
                break;
            case ushort item:
                builder.Emit(LinearInstructionKind.Constant, syntax, item);
                break;
            case byte item:
                builder.Emit(LinearInstructionKind.Constant, syntax, item);
                break;
            case int item:
                builder.Emit(LinearInstructionKind.Constant, syntax, item);
                if (type?.TypeKind == TypeKind.Enum && target?.Allows(EmissionDeclarationKind.Enum) == true)
                    builder.Add(new(LinearInstructionKind.EnumFromInt32, syntax, Type: type));
                break;
            default:
                return false;
        }
        return true;
    }
}
