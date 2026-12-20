using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly record struct LinearConstantPattern(TypeSymbol? EnumType, bool WidenLiteral)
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
        if (!isEnum && input.SpecialType is not (SpecialType.System_Int32 or SpecialType.System_Int64 or SpecialType.System_Boolean))
            return false;

        // Binding preserves the Int32 literal. Widen it so high subject bits still participate.
        var widen = input.SpecialType == SpecialType.System_Int64 && scalar.SpecialType == SpecialType.System_Int32 &&
            value is BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NumericLiteral };
        if (!widen && !CallableSignature.SameStorageType(input, scalar))
            return false;
        plan = new(isEnum ? input : null, widen);
        return true;
    }

    internal void NormalizeEnum(LinearBodyBuilder builder, SyntaxNode syntax)
    {
        if (EnumType is { } owner)
            builder.Add(new(LinearInstructionKind.EnumToInt32, syntax, Type: owner));
    }

    internal void Finish(LinearBodyBuilder builder, SyntaxNode syntax, int fail)
    {
        if (WidenLiteral)
            builder.Emit(LinearInstructionKind.Convert64, syntax);
        NormalizeEnum(builder, syntax);
        builder.Emit(LinearInstructionKind.Equal, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
    }
}
