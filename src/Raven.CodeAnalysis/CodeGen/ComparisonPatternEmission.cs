using System;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ComparisonPatternEmission
{
    internal static void Match(ExpressionGenerator host, BoundComparisonPattern pattern, TypeSymbol input, Generator scope)
    {
        if (input.TypeKind == TypeKind.Error || pattern.Value.Type is not { } operand || operand.TypeKind == TypeKind.Error)
        {
            Reject(host);
            return;
        }

        if (pattern.Operator is BoundComparisonPatternOperator.Equals or BoundComparisonPatternOperator.NotEquals &&
            !LinearPatternComparisons.TryNumeric(input, pattern, out _))
        {
            ConstantPatternEmission.Runtime(host, pattern.Value, input);
            if (pattern.Operator == BoundComparisonPatternOperator.NotEquals)
                Negate(host);
            return;
        }

        if (input.SpecialType != SpecialType.System_Object && input.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType &&
            operand.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
        {
            Operand(host, scope, input, pattern.Value);
            Apply(host, input, pattern.Operator);
            return;
        }

        Test(host, scope, input, pattern.Type, pattern.Value, pattern.Operator, null);
    }

    internal static void Range(ExpressionGenerator host, BoundRangePattern pattern, TypeSymbol input, Generator scope)
    {
        if (input.TypeKind == TypeKind.Error)
        {
            Reject(host);
            return;
        }

        var upper = pattern.IsUpperExclusive ? BoundComparisonPatternOperator.LessThan : BoundComparisonPatternOperator.LessThanOrEqual;
        Test(host, scope, input, pattern.Type, pattern.UpperBound, upper, pattern.LowerBound);
    }

    private static void Reject(ExpressionGenerator host)
    {
        host.ILGenerator.Emit(OpCodes.Pop);
        host.ILGenerator.Emit(OpCodes.Ldc_I4_0);
    }

    private static void Test(ExpressionGenerator host, Generator scope, TypeSymbol input, TypeSymbol expected, BoundExpression? right,
        BoundComparisonPatternOperator operation, BoundExpression? lower)
    {
        var il = host.ILGenerator;
        if (lower is null && right is null)
        {
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldc_I4_1);
            return;
        }

        var failed = il.DefineLabel();
        // ITuple returns boxed elements even when the binder knows the numeric type.
        var type = expected.GetNonNullableType();
        var subject = input.SpecialType == SpecialType.System_Object
            ? PatternReceiverEmission.Prepare(host, input, type, failed, false, out _)
            : Store(host, input, failed);
        if (lower is not null)
        {
            Compare(host, scope, subject, type, lower, BoundComparisonPatternOperator.GreaterThanOrEqual, failed);
            if (right is not null)
                il.Emit(OpCodes.Brfalse, failed);
        }
        if (right is not null)
            Compare(host, scope, subject, type, right, operation, failed);

        var done = il.DefineLabel();
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(failed);
        il.Emit(OpCodes.Ldc_I4_0);
        il.MarkLabel(done);
    }

    private static IILocal Store(ExpressionGenerator host, TypeSymbol type, ILLabel failed)
    {
        var il = host.ILGenerator;
        var clr = host.ResolveClrType(type);
        var local = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, local);
        if (type.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
            return local;

        il.Emit(OpCodes.Ldloca, local);
        il.Emit(OpCodes.Call, ValueConversionEmission.GetNullableHasValueGetter(clr));
        il.Emit(OpCodes.Brfalse, failed);
        il.Emit(OpCodes.Ldloca, local);
        il.Emit(OpCodes.Call, ValueConversionEmission.GetNullableGetValueOrDefault(clr));
        var value = il.DeclareLocal(host.ResolveClrType(type.GetNonNullableType()));
        il.Emit(OpCodes.Stloc, value);
        return value;
    }

    private static void Compare(ExpressionGenerator host, Generator scope, IILocal subject, TypeSymbol type,
        BoundExpression endpoint, BoundComparisonPatternOperator operation, ILLabel failed)
    {
        var il = host.ILGenerator;
        if (endpoint.Type is { } operand && operand.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            new ExpressionGenerator(scope, endpoint).Emit();
            var value = Store(host, operand, failed);
            il.Emit(OpCodes.Ldloc, subject);
            il.Emit(OpCodes.Ldloc, value);
        }
        else
        {
            il.Emit(OpCodes.Ldloc, subject);
            Operand(host, scope, type, endpoint);
        }
        Apply(host, type, operation);
    }

    private static void Operand(ExpressionGenerator host, Generator scope, TypeSymbol type, BoundExpression endpoint)
    {
        switch (endpoint)
        {
            case BoundConstantPattern { LiteralType: { } literal, ConstantValue: { } value }:
                PatternOperandEmission.Typed(host, value, type, literal);
                break;
            case BoundLiteralExpression { Value: { } value, Type: { } source }:
                PatternOperandEmission.Typed(host, value, type, source);
                break;
            case BoundFieldAccess field when field.Field.GetConstantValue() is { } value:
                PatternOperandEmission.Typed(host, value, type, field.Field.Type);
                break;
            default:
                new ExpressionGenerator(scope, endpoint).Emit();
                break;
        }
    }

    private static void Apply(ExpressionGenerator host, TypeSymbol type, BoundComparisonPatternOperator operation)
    {
        var il = host.ILGenerator;
        var width = type is NamedTypeSymbol { EnumUnderlyingType: { } underlying } ? underlying.SpecialType : type.SpecialType;
        if (width == SpecialType.System_Char)
        {
            if (host.Compilation.Options.UseGraphemeChar || host.Compilation.Options.UseUnicodeScalarChar)
            {
                PatternOperandEmission.CompareCharacters(host, type);
                il.Emit(OpCodes.Ldc_I4_0);
            }
            width = SpecialType.System_Int32;
        }

        if (!LinearPatternComparisons.TryPlan(width, operation, out var test))
            throw new InvalidOperationException($"Unsupported comparison pattern on '{type}'.");
        il.Emit(test.Operation switch
        {
            LinearInstructionKind.Equal => OpCodes.Ceq,
            LinearInstructionKind.Less => OpCodes.Clt,
            LinearInstructionKind.Greater => OpCodes.Cgt,
            LinearInstructionKind.UnsignedLess or LinearInstructionKind.LessOrUnordered => OpCodes.Clt_Un,
            LinearInstructionKind.UnsignedGreater or LinearInstructionKind.GreaterOrUnordered => OpCodes.Cgt_Un,
            _ => throw new InvalidOperationException("Unexpected comparison operation.")
        });
        if (test.Negate)
            Negate(host);
    }

    private static void Negate(ExpressionGenerator host)
    {
        host.ILGenerator.Emit(OpCodes.Ldc_I4_0);
        host.ILGenerator.Emit(OpCodes.Ceq);
    }
}
