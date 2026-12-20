using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearNumeric(LinearInstructionKind Operation, bool Negate)
{
    // Smaller unsigned operands have already been promoted to signed Int32.
    private static bool IsUnsigned(SpecialType type) =>
        type is SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_UIntPtr;

    internal static bool IsNumeric(SpecialType type) =>
        type is SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
            SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
            SpecialType.System_IntPtr or SpecialType.System_UIntPtr or SpecialType.System_Single or SpecialType.System_Double;

    internal static void EmitConversion(LinearBodyBuilder builder, IntrinsicTypeServices services,
        SpecialType source, SpecialType target, SyntaxNode syntax, bool isChecked = false)
    {
        if (isChecked && target is not (SpecialType.System_Single or SpecialType.System_Double))
        {
            builder.Add(new(LinearInstructionKind.CheckedConvert, syntax,
                Integer: (int)source, Type: services.GetSpecialType(target)));
            return;
        }
        if (IsUnsigned(source) && target is SpecialType.System_Single or SpecialType.System_Double)
        {
            builder.Emit(LinearInstructionKind.UnsignedConvertDouble, syntax);
            if (target == SpecialType.System_Single)
                builder.Emit(LinearInstructionKind.ConvertSingle, syntax);
            return;
        }

        // Widen before changing native integer signedness.
        if (target == SpecialType.System_IntPtr && source == SpecialType.System_UInt32)
            builder.Emit(LinearInstructionKind.ConvertUInt64, syntax);
        else if (target == SpecialType.System_UIntPtr && source is SpecialType.System_SByte or SpecialType.System_Int16 or SpecialType.System_Int32)
            builder.Emit(LinearInstructionKind.Convert64, syntax);

        var conversion = target switch
        {
            SpecialType.System_IntPtr => LinearInstructionKind.ConvertNativeInt,
            SpecialType.System_UIntPtr => LinearInstructionKind.ConvertNativeUInt,
            SpecialType.System_SByte => LinearInstructionKind.ConvertSByte,
            SpecialType.System_Byte => LinearInstructionKind.ConvertByte,
            SpecialType.System_Int16 => LinearInstructionKind.ConvertInt16,
            SpecialType.System_UInt16 => LinearInstructionKind.ConvertUInt16,
            SpecialType.System_UInt32 => LinearInstructionKind.ConvertUInt32,
            SpecialType.System_UInt64 when source is SpecialType.System_SByte or SpecialType.System_Int16 or SpecialType.System_Int32 or SpecialType.System_IntPtr => LinearInstructionKind.Convert64,
            SpecialType.System_UInt64 => LinearInstructionKind.ConvertUInt64,
            SpecialType.System_Int64 when source is SpecialType.System_UInt32 or SpecialType.System_UIntPtr => LinearInstructionKind.ConvertUInt64,
            SpecialType.System_Int64 => LinearInstructionKind.Convert64,
            SpecialType.System_Single => LinearInstructionKind.ConvertSingle,
            SpecialType.System_Double => LinearInstructionKind.ConvertDouble,
            _ => LinearInstructionKind.Convert32,
        };
        builder.Emit(conversion, syntax);
    }

    internal static bool TryCreate(SpecialType left, SpecialType right, BinaryOperatorKind kind,
        out LinearNumeric plan)
    {
        plan = default;
        if (kind is BinaryOperatorKind.ShiftLeft or BinaryOperatorKind.ShiftRight or BinaryOperatorKind.UnsignedShiftRight)
        {
            if (left is not (SpecialType.System_Int32 or SpecialType.System_Int64 or SpecialType.System_UInt32 or SpecialType.System_UInt64) ||
                right != SpecialType.System_Int32)
                return false;
            var shift = kind switch
            {
                BinaryOperatorKind.ShiftLeft => LinearInstructionKind.ShiftLeft,
                BinaryOperatorKind.UnsignedShiftRight => LinearInstructionKind.UnsignedShiftRight,
                _ when IsUnsigned(left) => LinearInstructionKind.UnsignedShiftRight,
                _ => LinearInstructionKind.ShiftRight,
            };
            plan = new(shift, false);
            return true;
        }

        if (left != right || !(IsNumeric(left) || left == SpecialType.System_Boolean &&
            kind is BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality or
                BinaryOperatorKind.BitwiseAnd or BinaryOperatorKind.BitwiseOr or BinaryOperatorKind.BitwiseXor))
            return false;

        var op = kind & ~BinaryOperatorKind.Checked;
        var isChecked = (kind & BinaryOperatorKind.Checked) != BinaryOperatorKind.None;
        var unsigned = IsUnsigned(left);
        var floating = left is SpecialType.System_Single or SpecialType.System_Double;
        LinearInstructionKind? operation = op switch
        {
            BinaryOperatorKind.Addition when isChecked && unsigned => LinearInstructionKind.UnsignedCheckedAdd,
            BinaryOperatorKind.Addition when isChecked => LinearInstructionKind.CheckedAdd,
            BinaryOperatorKind.Addition => LinearInstructionKind.Add,
            BinaryOperatorKind.Subtraction when isChecked && unsigned => LinearInstructionKind.UnsignedCheckedSubtract,
            BinaryOperatorKind.Subtraction when isChecked => LinearInstructionKind.CheckedSubtract,
            BinaryOperatorKind.Subtraction => LinearInstructionKind.Subtract,
            BinaryOperatorKind.Multiplication when isChecked && unsigned => LinearInstructionKind.UnsignedCheckedMultiply,
            BinaryOperatorKind.Multiplication when isChecked => LinearInstructionKind.CheckedMultiply,
            BinaryOperatorKind.Multiplication => LinearInstructionKind.Multiply,
            BinaryOperatorKind.Division when unsigned => LinearInstructionKind.UnsignedDivide,
            BinaryOperatorKind.Division => LinearInstructionKind.Divide,
            BinaryOperatorKind.Modulo when unsigned => LinearInstructionKind.UnsignedRemainder,
            BinaryOperatorKind.Modulo => LinearInstructionKind.Remainder,
            BinaryOperatorKind.BitwiseAnd => LinearInstructionKind.BitwiseAnd,
            BinaryOperatorKind.BitwiseOr => LinearInstructionKind.BitwiseOr,
            BinaryOperatorKind.BitwiseXor => LinearInstructionKind.BitwiseXor,
            BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality => LinearInstructionKind.Equal,
            // Negating an unordered comparison must keep NaN outside both inclusive ranges.
            BinaryOperatorKind.GreaterThanOrEqual when floating => LinearInstructionKind.LessOrUnordered,
            BinaryOperatorKind.LessThanOrEqual when floating => LinearInstructionKind.GreaterOrUnordered,
            BinaryOperatorKind.LessThan or BinaryOperatorKind.GreaterThanOrEqual when unsigned => LinearInstructionKind.UnsignedLess,
            BinaryOperatorKind.GreaterThan or BinaryOperatorKind.LessThanOrEqual when unsigned => LinearInstructionKind.UnsignedGreater,
            BinaryOperatorKind.LessThan or BinaryOperatorKind.GreaterThanOrEqual => LinearInstructionKind.Less,
            BinaryOperatorKind.GreaterThan or BinaryOperatorKind.LessThanOrEqual => LinearInstructionKind.Greater,
            _ => null,
        };
        if (operation is not { } selected)
            return false;
        plan = new(selected, op is BinaryOperatorKind.Inequality or BinaryOperatorKind.LessThanOrEqual or BinaryOperatorKind.GreaterThanOrEqual);
        return true;
    }

    internal void Emit(LinearBodyBuilder builder, SyntaxNode syntax)
    {
        builder.Emit(Operation, syntax);
        if (Negate)
            builder.Emit(LinearInstructionKind.Not, syntax);
    }
}
