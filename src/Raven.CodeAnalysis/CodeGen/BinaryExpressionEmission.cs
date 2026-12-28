using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class BinaryExpressionEmission
{
    internal static void Emit(ExpressionGenerator host, BoundBinaryExpression binary)
    {
        var op = binary.Operator;
        var kind = op.OperatorKind & ~(BinaryOperatorKind.Lifted | BinaryOperatorKind.Checked);
        if (kind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr)
        {
            ShortCircuit(host, binary, kind == BinaryOperatorKind.LogicalAnd);
            return;
        }

        if (host.TryEmitLiftedNullableValueEquality(binary, kind) ||
            host.TryEmitLiftedNullableValueRelational(binary, kind))
            return;

        if (kind is BinaryOperatorKind.Addition or BinaryOperatorKind.Subtraction &&
            (binary.Left.Type is PointerTypeSymbol || binary.Right.Type is PointerTypeSymbol))
        {
            PointerArithmetic(host, binary, kind);
            return;
        }

        // The binder can record conversions on the operator instead of the operands.
        host.EmitPreservedValue(binary.Left);
        ConvertOperand(host, binary.Left.Type, op.LeftType);
        var left = SpillIfNeeded(host, binary.Right, op.LeftType);
        host.EmitPreservedValue(binary.Right);
        ConvertOperand(host, binary.Right.Type, op.RightType);
        if (left is not null)
            RestorePair(host, left, host.ResolveClrType(op.RightType));
        host.EmitBinaryOperation(op);
    }

    private static IILocal? SpillIfNeeded(ExpressionGenerator host, BoundExpression right, TypeSymbol type)
    {
        // Both early exits and protected regions need an empty evaluation stack.
        if (right is BoundLiteralExpression or BoundLocalAccess or BoundParameterAccess or BoundDefaultValueExpression)
            return null;

        return BoundNodeFacts.RequiresEmptyStack(right)
            ? AssignmentEmission.Save(host, host.ResolveClrType(type))
            : null;
    }

    private static void RestorePair(ExpressionGenerator host, IILocal left, Type rightType)
    {
        var right = AssignmentEmission.Save(host, rightType);
        host.ILGenerator.Emit(OpCodes.Ldloc, left);
        host.ILGenerator.Emit(OpCodes.Ldloc, right);
    }

    internal static void ConvertOperand(ExpressionGenerator host, TypeSymbol? source, TypeSymbol target)
    {
        if (source is null || SymbolEqualityComparer.Default.Equals(source, target))
            return;

        var conversion = host.Compilation.ClassifyConversion(source, target);
        if (conversion.Exists)
            host.EmitConversion(source, target, conversion);
    }

    private static void ShortCircuit(ExpressionGenerator host, BoundBinaryExpression binary, bool conjunction)
    {
        var il = host.ILGenerator;
        var skip = il.DefineLabel();
        var done = il.DefineLabel();
        host.EmitPreservedValue(binary.Left);
        il.Emit(conjunction ? OpCodes.Brfalse : OpCodes.Brtrue, skip);
        host.EmitPreservedValue(binary.Right);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(skip);
        il.Emit(conjunction ? OpCodes.Ldc_I4_0 : OpCodes.Ldc_I4_1);
        il.MarkLabel(done);
    }

    private static void PointerArithmetic(ExpressionGenerator host, BoundBinaryExpression binary, BinaryOperatorKind kind)
    {
        var il = host.ILGenerator;
        var first = binary.Left.Type as PointerTypeSymbol;
        var second = binary.Right.Type as PointerTypeSymbol;
        var element = host.ResolveClrType((first ?? second!).PointedAtType);

        // Scale the offset in place so even integer + pointer evaluates left to right.
        host.EmitExpression(binary.Left);
        if (first is null)
            Scale(host, element);

        IILocal? left = null;
        if (BoundNodeFacts.RequiresEmptyStack(binary.Right))
            left = AssignmentEmission.Save(host, first is null ? typeof(IntPtr) : host.ResolveClrType(first));

        host.EmitExpression(binary.Right);
        if (second is null)
            Scale(host, element);
        if (left is not null)
            RestorePair(host, left, second is null ? typeof(IntPtr) : host.ResolveClrType(second));

        il.Emit(kind == BinaryOperatorKind.Addition ? OpCodes.Add : OpCodes.Sub);
        if (first is not null && second is not null)
        {
            il.Emit(OpCodes.Sizeof, element);
            il.Emit(OpCodes.Conv_I);
            il.Emit(OpCodes.Div);
        }
    }

    private static void Scale(ExpressionGenerator host, Type element)
    {
        var il = host.ILGenerator;
        il.Emit(OpCodes.Conv_I);
        il.Emit(OpCodes.Sizeof, element);
        il.Emit(OpCodes.Conv_I);
        il.Emit(OpCodes.Mul);
    }
}
