using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class BinaryOperationEmission
{
    internal static void Emit(ExpressionGenerator host, BoundBinaryOperator op)
    {
        var il = host.ILGenerator;
        var kind = op.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
        if (op.LeftType.SpecialType == SpecialType.System_Decimal && op.RightType.SpecialType == SpecialType.System_Decimal)
        {
            il.Emit(OpCodes.Call, DecimalMethods.Get(kind));
            return;
        }

        if (op.MethodSymbol is { } method)
        {
            if (method is { IsStatic: true, IsAbstract: true, ContainingType.TypeKind: TypeKind.Interface } &&
                op.LeftType is TypeParameterSymbol)
                il.Emit(OpCodes.Constrained, host.ResolveClrType(op.LeftType));

            il.Emit(OpCodes.Call, host.GetMethodInfo(method));
            return;
        }

        var type = (op.LeftType as NamedTypeSymbol)?.EnumUnderlyingType?.SpecialType ?? op.LeftType.SpecialType;
        var unsignedOperand = op.LeftType is PointerTypeSymbol || type is SpecialType.System_Byte
            or SpecialType.System_UInt16 or SpecialType.System_Char
            or SpecialType.System_UInt32 or SpecialType.System_UInt64 or SpecialType.System_UIntPtr;
        // Invert unordered floating comparisons so inclusive comparisons with NaN stay false.
        var unordered = unsignedOperand || type is SpecialType.System_Single or SpecialType.System_Double;
        var checkedInteger = (op.OperatorKind & BinaryOperatorKind.Checked) != 0;
        var code = kind switch
        {
            BinaryOperatorKind.Addition when checkedInteger => unsignedOperand ? OpCodes.Add_Ovf_Un : OpCodes.Add_Ovf,
            BinaryOperatorKind.Addition => OpCodes.Add,
            BinaryOperatorKind.Subtraction when checkedInteger => unsignedOperand ? OpCodes.Sub_Ovf_Un : OpCodes.Sub_Ovf,
            BinaryOperatorKind.Subtraction => OpCodes.Sub,
            BinaryOperatorKind.Multiplication when checkedInteger => unsignedOperand ? OpCodes.Mul_Ovf_Un : OpCodes.Mul_Ovf,
            BinaryOperatorKind.Multiplication => OpCodes.Mul,
            BinaryOperatorKind.Division => unsignedOperand ? OpCodes.Div_Un : OpCodes.Div,
            BinaryOperatorKind.Modulo => unsignedOperand ? OpCodes.Rem_Un : OpCodes.Rem,
            BinaryOperatorKind.BitwiseAnd => OpCodes.And,
            BinaryOperatorKind.BitwiseOr => OpCodes.Or,
            BinaryOperatorKind.BitwiseXor => OpCodes.Xor,
            BinaryOperatorKind.ShiftLeft => OpCodes.Shl,
            BinaryOperatorKind.ShiftRight => unsignedOperand ? OpCodes.Shr_Un : OpCodes.Shr,
            BinaryOperatorKind.UnsignedShiftRight => OpCodes.Shr_Un,
            BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality => OpCodes.Ceq,
            BinaryOperatorKind.GreaterThan => unsignedOperand ? OpCodes.Cgt_Un : OpCodes.Cgt,
            BinaryOperatorKind.LessThan => unsignedOperand ? OpCodes.Clt_Un : OpCodes.Clt,
            BinaryOperatorKind.GreaterThanOrEqual => unordered ? OpCodes.Clt_Un : OpCodes.Clt,
            BinaryOperatorKind.LessThanOrEqual => unordered ? OpCodes.Cgt_Un : OpCodes.Cgt,
            _ => throw new InvalidOperationException($"Invalid operator kind '{kind}'")
        };
        il.Emit(code);
        if (kind is BinaryOperatorKind.Inequality or BinaryOperatorKind.GreaterThanOrEqual or BinaryOperatorKind.LessThanOrEqual)
        {
            il.Emit(OpCodes.Ldc_I4_0);
            il.Emit(OpCodes.Ceq);
        }
    }

    private static class DecimalMethods
    {
        private static readonly MethodInfo Addition = Resolve("op_Addition");
        private static readonly MethodInfo Subtraction = Resolve("op_Subtraction");
        private static readonly MethodInfo Multiplication = Resolve("op_Multiply");
        private static readonly MethodInfo Division = Resolve("op_Division");
        private static readonly MethodInfo Modulo = Resolve("op_Modulus");
        private static readonly MethodInfo Equality = Resolve("op_Equality");
        private static readonly MethodInfo Inequality = Resolve("op_Inequality");
        private static readonly MethodInfo LessThan = Resolve("op_LessThan");
        private static readonly MethodInfo GreaterThan = Resolve("op_GreaterThan");
        private static readonly MethodInfo LessThanOrEqual = Resolve("op_LessThanOrEqual");
        private static readonly MethodInfo GreaterThanOrEqual = Resolve("op_GreaterThanOrEqual");

        private static MethodInfo Resolve(string name) =>
            typeof(decimal).GetMethod(name, [typeof(decimal), typeof(decimal)])
                ?? throw new MissingMethodException(typeof(decimal).FullName, name);

        internal static MethodInfo Get(BinaryOperatorKind kind) => kind switch
        {
            BinaryOperatorKind.Addition => Addition,
            BinaryOperatorKind.Subtraction => Subtraction,
            BinaryOperatorKind.Multiplication => Multiplication,
            BinaryOperatorKind.Division => Division,
            BinaryOperatorKind.Modulo => Modulo,
            BinaryOperatorKind.Equality => Equality,
            BinaryOperatorKind.Inequality => Inequality,
            BinaryOperatorKind.LessThan => LessThan,
            BinaryOperatorKind.GreaterThan => GreaterThan,
            BinaryOperatorKind.LessThanOrEqual => LessThanOrEqual,
            BinaryOperatorKind.GreaterThanOrEqual => GreaterThanOrEqual,
            _ => throw new InvalidOperationException($"Invalid decimal operator '{kind}'")
        };
    }
}
