using System;
using System.Globalization;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ConstantPatternEmission
{
    private static readonly MethodInfo ObjectEquals = typeof(object).GetMethod(nameof(object.Equals), [typeof(object), typeof(object)])!;
    private static readonly MethodInfo TextEquals = typeof(string).GetMethod("op_Equality", [typeof(string), typeof(string)])!;
    private static readonly MethodInfo DecimalEquals = typeof(decimal).GetMethod("op_Equality", [typeof(decimal), typeof(decimal)])!;

    internal static void Match(ExpressionGenerator host, BoundConstantPattern pattern, TypeSymbol input, Generator scope)
    {
        var il = host.ILGenerator;
        IILocal? original = null;
        if (pattern.Designator is not null and not BoundDiscardDesignator)
        {
            original = il.DeclareLocal(host.ResolveClrType(input));
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Stloc, original);
        }

        if (PatternTypeFacts.IsNullConstantPattern(pattern))
            Null(host, input);
        else if (input is NamedTypeSymbol carrier && input.TryGetUnion() is UnionSymbol { TypeKind: TypeKind.Class })
        {
            var done = UnionPatternEmission.LoadClassValue(host, carrier);
            Test(host, pattern, host.Compilation.GetSpecialType(SpecialType.System_Object));
            il.MarkLabel(done);
        }
        else
            Test(host, pattern, input);

        if (original is not null)
        {
            var done = il.DefineLabel();
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Brfalse, done);
            PatternCaptureEmission.FromLocal(host, pattern.Designator, original, scope);
            il.MarkLabel(done);
        }
    }

    private static void Test(ExpressionGenerator host, BoundConstantPattern pattern, TypeSymbol input)
    {
        var il = host.ILGenerator;
        var expression = pattern.Expression;
        if (expression is BoundUnitExpression && input.SpecialType == SpecialType.System_Unit)
        {
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldc_I4_1);
            return;
        }

        // A runtime member or a conversion may execute user code.
        if (expression is not null and not BoundLiteralExpression &&
            expression.Symbol is not FieldSymbol { IsConst: true } and not FieldSymbol { ContainingType.TypeKind: TypeKind.Enum })
        {
            Runtime(host, expression, input);
            return;
        }

        var value = pattern.ConstantValue;
        if (value is null)
        {
            Null(host, input);
            return;
        }

        var type = input.GetNonNullableType();
        if (value is string text)
        {
            if (type.SpecialType != SpecialType.System_String)
            {
                Box(host, input);
                il.Emit(OpCodes.Isinst, typeof(string));
            }
            il.Emit(OpCodes.Ldstr, text);
            il.Emit(OpCodes.Call, TextEquals);
            return;
        }

        var source = pattern.Type.UnwrapLiteralType() ?? pattern.Type;
        if (type.TypeKind != TypeKind.Enum && !LinearNumeric.IsNumeric(type.SpecialType) &&
            type.SpecialType is not (SpecialType.System_Boolean or SpecialType.System_Decimal or SpecialType.System_Char))
        {
            Box(host, input);
            PatternOperandEmission.Boxed(host, source, value);
            il.Emit(OpCodes.Call, ObjectEquals);
            return;
        }

        if (input.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            var clr = host.ResolveClrType(input);
            var local = il.DeclareLocal(clr);
            var done = il.DefineLabel();
            il.Emit(OpCodes.Stloc, local);
            il.Emit(OpCodes.Ldloca, local);
            il.Emit(OpCodes.Call, ValueConversionEmission.GetNullableHasValueGetter(clr));
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Brfalse, done);
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldloca, local);
            il.Emit(OpCodes.Call, ValueConversionEmission.GetNullableGetValueOrDefault(clr));
            Typed(host, type, source, value);
            il.MarkLabel(done);
            return;
        }
        Typed(host, type, source, value);
    }

    private static void Typed(ExpressionGenerator host, TypeSymbol type, TypeSymbol source, object value)
    {
        var il = host.ILGenerator;
        if (type.SpecialType == SpecialType.System_Decimal)
        {
            host.EmitDecimalConstant(Convert.ToDecimal(value, CultureInfo.InvariantCulture));
            il.Emit(OpCodes.Call, DecimalEquals);
            return;
        }

        if (LinearConstantPattern.IsNaN(value))
        {
            // Constant NaN matches NaN, unlike an explicit equality comparison.
            il.Emit(OpCodes.Dup);
            il.Emit(OpCodes.Ceq);
            il.Emit(OpCodes.Ldc_I4_0);
        }
        else
            PatternOperandEmission.Typed(host, value, type, source);
        il.Emit(OpCodes.Ceq);
    }

    internal static void Runtime(ExpressionGenerator host, BoundExpression expression, TypeSymbol input)
    {
        Box(host, input);
        host.EmitExpression(expression);
        if (expression.Type is { } type)
            Box(host, type);
        host.ILGenerator.Emit(OpCodes.Call, ObjectEquals);
    }

    private static void Box(ExpressionGenerator host, TypeSymbol type)
    {
        if (PatternTypeFacts.RequiresValueTypeHandling(type) && type.TypeKind != TypeKind.Error)
            host.ILGenerator.Emit(OpCodes.Box, Generator.InstantiateType(host.ResolveClrType(type)));
    }

    internal static void Null(ExpressionGenerator host, TypeSymbol input)
    {
        var il = host.ILGenerator;
        var clr = host.ResolveClrType(input);
        if (clr.IsGenericParameter)
            il.Emit(OpCodes.Box, clr);
        else if (input is NamedTypeSymbol carrier && input.TryGetUnion() is UnionSymbol union)
        {
            if (union.TypeKind == TypeKind.Class)
            {
                var done = UnionPatternEmission.LoadClassValue(host, carrier, nullMatches: true);
                il.Emit(OpCodes.Ldnull);
                il.Emit(OpCodes.Ceq);
                il.MarkLabel(done);
                return;
            }
            HasNoValue(host, clr, host.GetMethodInfo(UnionPatternEmission.Getter(carrier, "HasValue")));
            return;
        }
        else if (input.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            HasNoValue(host, clr, ValueConversionEmission.GetNullableHasValueGetter(clr));
            return;
        }
        else if (input.IsValueType)
        {
            il.Emit(OpCodes.Pop);
            il.Emit(OpCodes.Ldc_I4_0);
            return;
        }

        il.Emit(OpCodes.Ldnull);
        il.Emit(OpCodes.Ceq);
    }

    private static void HasNoValue(ExpressionGenerator host, Type clr, MethodInfo getter)
    {
        var il = host.ILGenerator;
        var local = il.DeclareLocal(clr);
        il.Emit(OpCodes.Stloc, local);
        il.Emit(OpCodes.Ldloca, local);
        il.Emit(OpCodes.Call, getter);
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ceq);
    }
}
