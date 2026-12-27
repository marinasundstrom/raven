using System;
using System.Globalization;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.ValueConversionEmission;

namespace Raven.CodeAnalysis.CodeGen;

internal partial class ExpressionGenerator
{
    // ============================================
    // Entry points
    // ============================================

    private void EmitIsPatternExpression(BoundIsPatternExpression e, EmitContext context)
    {
        EmitExpression(e.Expression);

        var inputType =
            e.Expression.Type
            ?? Compilation.GetSpecialType(SpecialType.System_Object);

        if (inputType.TypeKind == TypeKind.Error)
            inputType = Compilation.GetSpecialType(SpecialType.System_Object);

        EmitPattern(e.Pattern, inputType, scope: null);
    }

    private void EmitMatchExpression(BoundMatchExpression matchExpression, EmitContext context)
    {
        var lowered = Lowerer.LowerExpression(MethodSymbol, matchExpression);
        if (lowered is BoundMatchExpression)
            throw new InvalidOperationException("BoundMatchExpression should be lowered before code generation.");

        EmitExpression(lowered, context);
    }

    internal void EmitPattern(BoundPattern pattern, TypeSymbol inputType, Generator? scope = null, IILocal? scrutineeLocal2 = null)
        => PatternEmission.Match(this, pattern, inputType, scope ?? this, scrutineeLocal2);

    internal void EmitPatternTestBranchFalse(BoundPattern pattern, TypeSymbol inputType, Generator scope,
        ILLabel labelFail, IILocal? scrutineeLocal2 = null)
        => PatternEmission.BranchFalse(this, pattern, inputType, scope, labelFail, scrutineeLocal2);

    // ============================================
    // Constant patterns (typed, avoid boxing)
    // ============================================

    internal void EmitLiteralInTargetType(object value, TypeSymbol targetType, TypeSymbol sourceType)
    {
        // Unwrap literal wrapper types
        if (targetType is LiteralTypeSymbol lt)
            targetType = lt.UnderlyingType;

        var litUnderlying = sourceType is LiteralTypeSymbol ls ? ls.UnderlyingType : sourceType;

        // Enums compare via underlying integral type
        if (targetType.TypeKind == TypeKind.Enum)
            targetType = ((NamedTypeSymbol)targetType).EnumUnderlyingType
                ?? Compilation.GetSpecialType(SpecialType.System_Int32);

        if (litUnderlying.TypeKind == TypeKind.Enum)
            litUnderlying = ((NamedTypeSymbol)litUnderlying).EnumUnderlyingType
                ?? Compilation.GetSpecialType(SpecialType.System_Int32);

        switch (targetType.SpecialType)
        {
            case SpecialType.System_Boolean:
                ILGenerator.Emit((bool)value ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
                return;

            case SpecialType.System_Char when Compilation.Options.UseGraphemeChar:
                EmitGraphemeLiteral(value.ToString()!);
                return;
            case SpecialType.System_Char:
                ILGenerator.Emit(OpCodes.Ldc_I4, value is System.Text.Rune scalar ? scalar.Value : (int)Convert.ToChar(value));
                return;

            case SpecialType.System_SByte:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToSByte(value));
                return;

            case SpecialType.System_Byte:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToByte(value));
                return;

            case SpecialType.System_Int16:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToInt16(value));
                return;

            case SpecialType.System_UInt16:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt16(value));
                return;

            case SpecialType.System_Int32:
                ILGenerator.Emit(OpCodes.Ldc_I4, Convert.ToInt32(value));
                return;

            case SpecialType.System_UInt32:
                unchecked { ILGenerator.Emit(OpCodes.Ldc_I4, (int)Convert.ToUInt32(value)); }
                return;

            case SpecialType.System_Int64:
                ILGenerator.Emit(OpCodes.Ldc_I8, Convert.ToInt64(value));
                return;

            case SpecialType.System_UInt64:
                unchecked { ILGenerator.Emit(OpCodes.Ldc_I8, (long)Convert.ToUInt64(value)); }
                return;

            case SpecialType.System_Single:
                ILGenerator.Emit(OpCodes.Ldc_R4, Convert.ToSingle(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_Double:
                ILGenerator.Emit(OpCodes.Ldc_R8, Convert.ToDouble(value, CultureInfo.InvariantCulture));
                return;

            case SpecialType.System_String:
                ILGenerator.Emit(OpCodes.Ldstr, (string)value);
                return;
        }

        // Fallback: boxed constant (caller must compare via Equals)
        EmitConstantAsObject(litUnderlying, value);
    }

    internal void EmitConstantAsObject(TypeSymbol sourceType, object value)
    {
        if (Compilation.Options.UseGraphemeChar && sourceType.SpecialType == SpecialType.System_Char)
        {
            EmitGraphemeLiteral(value.ToString()!);
            ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
            return;
        }
        switch (value)
        {
            case string s:
                ILGenerator.Emit(OpCodes.Ldstr, s);
                return;

            case decimal number:
                EmitDecimalConstant(number);
                ILGenerator.Emit(OpCodes.Box, typeof(decimal));
                return;

            case System.Text.Rune scalar:
                ILGenerator.Emit(OpCodes.Ldc_I4, scalar.Value);
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;

            case char ch:
                ILGenerator.Emit(OpCodes.Ldc_I4, (int)ch);
                ILGenerator.Emit(OpCodes.Conv_U2);
                ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;

            case bool b:
                ILGenerator.Emit(b ? OpCodes.Ldc_I4_1 : OpCodes.Ldc_I4_0);
                ILGenerator.Emit(OpCodes.Box, typeof(bool));
                return;

            default:
                EmitLiteral(value);
                if (sourceType.IsValueType)
                    ILGenerator.Emit(OpCodes.Box, ResolveClrType(sourceType));
                return;
        }
    }

    internal static bool IsNullConstantPattern(BoundConstantPattern pattern)
        => pattern.LiteralType is null &&
           (pattern.Expression is null && pattern.ConstantValue is null ||
            pattern.Expression is not null && IsNullConstantExpression(pattern.Expression));

    private static bool IsNullConstantExpression(BoundExpression expression)
        => expression is BoundTypeExpression { Type: NullTypeSymbol }
            or BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral };

    internal static bool RequiresValueTypeHandling(TypeSymbol typeSymbol)
    {
        // An annotated generic parameter still has the runtime representation of
        // that parameter; T? on an unconstrained T is not a reference-type slot.
        if (typeSymbol.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            typeSymbol = typeSymbol.GetNonNullableType();

        return typeSymbol.IsValueType || typeSymbol is TypeParameterSymbol { IsReferenceType: false };
    }

    internal static bool ClrTypesMatch(Type? left, Type? right)
    {
        if (ReferenceEquals(left, right))
            return true;

        if (left is null || right is null)
            return false;

        if (left == right)
            return true;

        if (left.IsArray || right.IsArray)
        {
            if (!RuntimeMethodSignature.SameArrayShape(left, right))
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsByRef || right.IsByRef)
        {
            if (!left.IsByRef || !right.IsByRef)
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsPointer || right.IsPointer)
        {
            if (!left.IsPointer || !right.IsPointer)
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsGenericType || right.IsGenericType)
        {
            if (!left.IsGenericType || !right.IsGenericType)
                return false;

            var leftDefinition = left.GetGenericTypeDefinition();
            var rightDefinition = right.GetGenericTypeDefinition();
            if (!ReferenceEquals(leftDefinition, rightDefinition) && leftDefinition != rightDefinition)
                return false;

            var leftArgs = left.GetGenericArguments();
            var rightArgs = right.GetGenericArguments();
            if (leftArgs.Length != rightArgs.Length)
                return false;

            for (var i = 0; i < leftArgs.Length; i++)
            {
                if (!ClrTypesMatch(leftArgs[i], rightArgs[i]))
                    return false;
            }

            return true;
        }

        if (left.IsGenericParameter || right.IsGenericParameter)
        {
            if (!left.IsGenericParameter || !right.IsGenericParameter)
                return false;
            return left.GenericParameterPosition == right.GenericParameterPosition &&
                   string.Equals(left.Name, right.Name, StringComparison.Ordinal);
        }

        return string.Equals(left.FullName, right.FullName, StringComparison.Ordinal) &&
               Equals(left.Assembly, right.Assembly);
    }

    // Helpers

    private void EmitDefaultValue(TypeSymbol type, EmitContext context)
    {
        if (type is PointerTypeSymbol)
        {
            EmitDefaultValue(type);
            return;
        }

        if (type.TypeKind == TypeKind.Error)
        {
            ILGenerator.Emit(OpCodes.Ldnull);
            return;
        }

        var clr = ResolveClrType(type);

        if (!clr.IsValueType)
        {
            ILGenerator.Emit(OpCodes.Ldnull);
            return;
        }

        var tmp = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Ldloca_S, tmp);
        ILGenerator.Emit(OpCodes.Initobj, clr);
        ILGenerator.Emit(OpCodes.Ldloc, tmp);
    }

    internal void EmitProjectedCharacterCompare(TypeSymbol type)
    {
        var clr = Generator.InstantiateType(ResolveClrType(type));

        var rightLocal = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Stloc, rightLocal); // pop right

        var leftLocal = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Stloc, leftLocal); // pop left

        var comparerType = typeof(System.Collections.Generic.Comparer<>).MakeGenericType(clr);
        MethodInfo defaultGetter;
        MethodInfo compareMethod;
        try
        {
            defaultGetter = comparerType.GetProperty("Default")!.GetGetMethod()!;
            compareMethod = comparerType.GetMethod("Compare", new[] { clr, clr })!;
        }
        catch (NotSupportedException)
        {
            // Source types are still being emitted. Map definition members rather
            // than reflecting over a TypeBuilderInstantiation.
            var definition = typeof(System.Collections.Generic.Comparer<>);
            defaultGetter = TypeBuilder.GetMethod(comparerType, definition.GetProperty("Default")!.GetGetMethod()!);
            compareMethod = TypeBuilder.GetMethod(comparerType, definition.GetMethod("Compare")!);
        }

        ILGenerator.Emit(OpCodes.Call, defaultGetter);
        ILGenerator.Emit(OpCodes.Ldloc, leftLocal);
        ILGenerator.Emit(OpCodes.Ldloc, rightLocal);
        ILGenerator.Emit(OpCodes.Callvirt, compareMethod); // int
    }
}
