using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearConstantPattern(TypeSymbol? EnumType, LinearInstructionKind? Conversion)
{
    // Only built-in conversions preserve the literal for this test.
    internal static bool IsNullLiteral(BoundExpression expression)
    {
        while (expression is BoundConversionExpression { IsUserDefined: false } conversion)
            expression = conversion.Expression;
        return expression is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral };
    }

    internal static BoundExpression? ComparedWithNull(BoundExpression left, BoundExpression right) =>
        IsNullLiteral(left) ? right : IsNullLiteral(right) ? left : null;

    internal static bool IsNull(BoundConstantPattern pattern) =>
        pattern.LiteralType is { ConstantValue: null } ||
        pattern.Expression is { } value && IsNullLiteral(value);

    internal static bool IsText(TypeSymbol input, BoundExpression value) =>
        input.GetNonNullableType().SpecialType == SpecialType.System_String &&
        value.Type?.GetNonNullableType().SpecialType == SpecialType.System_String;

    internal static bool TryScalar(TypeSymbol input, BoundExpression value, out LinearConstantPattern plan)
    {
        plan = default;
        if (value.Type is not { } scalar)
            return false;
        var isEnum = input.TypeKind == TypeKind.Enum;
        if (!isEnum && input.SpecialType != SpecialType.System_Boolean && !LinearNumeric.IsNumeric(input.SpecialType))
            return false;

        LinearInstructionKind? conversion = null;
        if (!CallableSignature.SameStorageType(input, scalar))
        {
            if (value is not BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NumericLiteral })
                return false;
            conversion = (scalar.SpecialType, input.SpecialType) switch
            {
                (SpecialType.System_Int32, SpecialType.System_IntPtr) => LinearInstructionKind.ConvertNativeInt,
                (SpecialType.System_Int32, SpecialType.System_UIntPtr) => LinearInstructionKind.ConvertNativeUInt,
                (SpecialType.System_Int32, SpecialType.System_Int64) => LinearInstructionKind.Convert64,
                (SpecialType.System_Int32 or SpecialType.System_Int64, SpecialType.System_Single) => LinearInstructionKind.ConvertSingle,
                (SpecialType.System_Int32 or SpecialType.System_Int64 or SpecialType.System_Single, SpecialType.System_Double) => LinearInstructionKind.ConvertDouble,
                _ => null
            };
            if (conversion is null)
                return false;
        }
        plan = new(isEnum ? input : null, conversion);
        return true;
    }

    internal static bool IsNaN(object? value) => value is double d && double.IsNaN(d) || value is float f && float.IsNaN(f);

    internal void NormalizeEnum(LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (EnumType is { } owner)
            builder.Add(new(LinearInstructionKind.EnumToInt32, syntax, Type: owner));
    }

    internal void Finish(LinearBodyBuilder builder, SyntaxNode syntax, int fail)
    {
        if (Conversion is { } conversion)
            builder.Emit(conversion, syntax);
        NormalizeEnum(builder, syntax);
        builder.Emit(LinearInstructionKind.Equal, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
    }
}
