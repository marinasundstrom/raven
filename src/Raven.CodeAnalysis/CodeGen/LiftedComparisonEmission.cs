using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class LiftedComparisonEmission
{
    internal static bool TryEmit(ExpressionGenerator host, BoundBinaryExpression binary, BinaryOperatorKind kind)
    {
        var token = kind switch
        {
            BinaryOperatorKind.Equality => SyntaxKind.EqualsEqualsToken,
            BinaryOperatorKind.Inequality => SyntaxKind.NotEqualsToken,
            BinaryOperatorKind.LessThan => SyntaxKind.LessThanToken,
            BinaryOperatorKind.GreaterThan => SyntaxKind.GreaterThanToken,
            BinaryOperatorKind.LessThanOrEqual => SyntaxKind.LessThanOrEqualsToken,
            BinaryOperatorKind.GreaterThanOrEqual => SyntaxKind.GreaterThanOrEqualsToken,
            _ => SyntaxKind.None
        };
        var equality = kind is BinaryOperatorKind.Equality or BinaryOperatorKind.Inequality;
        if (token == SyntaxKind.None || binary.Operator.MethodSymbol is not null ||
            (!equality && (binary.Operator.OperatorKind & BinaryOperatorKind.Lifted) == 0))
            return false;

        var left = binary.Left.Type?.UnwrapLiteralType() ?? binary.Operator.LeftType;
        var right = binary.Right.Type?.UnwrapLiteralType() ?? binary.Operator.RightType;
        var leftValue = Underlying(left);
        var rightValue = Underlying(right);
        if (leftValue is null && rightValue is null)
            return false;
        // A null literal tests presence, even for structs with no equality operator.
        if (equality && leftValue is not null && binary.Right is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral })
            return CompareNull(host, binary.Left, left, kind);
        if (equality && rightValue is not null && binary.Left is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral })
            return CompareNull(host, binary.Right, right, kind);

        if (!BoundBinaryOperator.TryLookup(host.Compilation, token, leftValue ?? left, rightValue ?? right, out var comparison))
            return false;

        // Both operands run once in source order, even when the first is absent.
        var il = host.ILGenerator;
        var leftClr = host.ResolveClrType(left);
        var rightClr = host.ResolveClrType(right);
        host.EmitExpression(binary.Left);
        var leftLocal = AssignmentEmission.Save(host, leftClr);
        host.EmitExpression(binary.Right);
        var rightLocal = AssignmentEmission.Save(host, rightClr);
        var absent = il.DefineLabel();
        var done = il.DefineLabel();
        var unequal = kind == BinaryOperatorKind.Inequality;
        if (leftValue is not null)
        {
            HasValue(host, leftLocal, leftClr);
            if (equality && rightValue is not null)
            {
                var present = il.DefineLabel();
                il.Emit(OpCodes.Brtrue, present);
                // With no left value, inequality is exactly right.HasValue.
                HasValue(host, rightLocal, rightClr);
                if (!unequal)
                {
                    il.Emit(OpCodes.Ldc_I4_0);
                    il.Emit(OpCodes.Ceq);
                }
                il.Emit(OpCodes.Br, done);
                il.MarkLabel(present);
            }
            else
                il.Emit(OpCodes.Brfalse, absent);
        }

        if (rightValue is not null)
        {
            HasValue(host, rightLocal, rightClr);
            il.Emit(OpCodes.Brfalse, absent);
        }

        Load(host, leftLocal, leftClr, left, leftValue, comparison.LeftType);
        Load(host, rightLocal, rightClr, right, rightValue, comparison.RightType);
        BinaryOperationEmission.Emit(host, comparison);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(absent);
        il.Emit(unequal ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
        return true;
    }

    private static bool CompareNull(ExpressionGenerator host, BoundExpression value, TypeSymbol type, BinaryOperatorKind kind)
    {
        var owner = host.ResolveClrType(type);
        host.EmitExpression(value);
        HasValue(host, AssignmentEmission.Save(host, owner), owner);
        if (kind == BinaryOperatorKind.Equality)
        {
            host.ILGenerator.Emit(OpCodes.Ldc_I4_0);
            host.ILGenerator.Emit(OpCodes.Ceq);
        }
        return true;
    }

    private static TypeSymbol? Underlying(TypeSymbol type) =>
        type is NullableTypeSymbol { UnderlyingType.IsValueType: true } nullable ? nullable.UnderlyingType : null;

    private static void HasValue(ExpressionGenerator host, IILocal local, Type owner)
    {
        host.ILGenerator.Emit(OpCodes.Ldloca, local);
        host.ILGenerator.Emit(OpCodes.Call, ValueConversionEmission.GetNullableHasValueGetter(owner));
    }

    private static void Load(ExpressionGenerator host, IILocal local, Type owner, TypeSymbol type,
        TypeSymbol? underlying, TypeSymbol target)
    {
        if (underlying is null)
            host.ILGenerator.Emit(OpCodes.Ldloc, local);
        else
        {
            host.ILGenerator.Emit(OpCodes.Ldloca, local);
            host.ILGenerator.Emit(OpCodes.Call, ValueConversionEmission.GetNullableGetValueOrDefault(owner));
        }
        BinaryExpressionEmission.ConvertOperand(host, underlying ?? type, target);
    }
}
