using System;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnaryExpressionEmission
{
    internal static void Emit(ExpressionGenerator host, BoundUnaryExpression node)
    {
        var il = host.ILGenerator;
        host.EmitPreservedValue(node.Operand);
        switch (node.Operator.OperatorKind)
        {
            case BoundUnaryOperatorKind.CheckedUnaryMinus:
                // Multiplying by -1 checks signed overflow without stacking a zero before the operand.
                if (node.Operator.ResultType.SpecialType == SpecialType.System_Int64)
                    il.Emit(OpCodes.Ldc_I8, -1L);
                else
                    il.Emit(OpCodes.Ldc_I4_M1);
                il.Emit(OpCodes.Mul_Ovf);
                break;
            case BoundUnaryOperatorKind.UnaryMinus:
                il.Emit(OpCodes.Neg);
                break;
            case BoundUnaryOperatorKind.UnaryPlus:
                break;
            case BoundUnaryOperatorKind.LogicalNot:
                il.Emit(OpCodes.Ldc_I4_0);
                il.Emit(OpCodes.Ceq);
                break;
            case BoundUnaryOperatorKind.BitwiseNot:
                il.Emit(OpCodes.Not);
                break;
            default:
                throw new NotSupportedException($"Unsupported unary operator '{node.Operator.OperatorKind}'.");
        }
    }
}
