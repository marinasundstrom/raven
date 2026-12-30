using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearPatternComparisons(LinearBodyTypes types, LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal static bool TryNumeric(TypeSymbol input, BoundComparisonPattern pattern, out LinearNumeric comparison)
    {
        comparison = default;
        var width = input.SpecialType;
        if (!LinearNumeric.IsNumeric(width) ||
            !CallableSignature.SameStorageType(input, pattern.InputType) ||
            pattern.Value.Type is not { } valueType || !CallableSignature.SameStorageType(input, valueType))
            return false;

        return TryPlan(width, pattern.Operator, out comparison);
    }

    internal static bool TryPlan(SpecialType width, BoundComparisonPatternOperator operation, out LinearNumeric comparison)
    {
        var kind = operation switch
        {
            BoundComparisonPatternOperator.Equals => BinaryOperatorKind.Equality,
            BoundComparisonPatternOperator.NotEquals => BinaryOperatorKind.Inequality,
            BoundComparisonPatternOperator.LessThan => BinaryOperatorKind.LessThan,
            BoundComparisonPatternOperator.LessThanOrEqual => BinaryOperatorKind.LessThanOrEqual,
            BoundComparisonPatternOperator.GreaterThan => BinaryOperatorKind.GreaterThan,
            BoundComparisonPatternOperator.GreaterThanOrEqual => BinaryOperatorKind.GreaterThanOrEqual,
            _ => BinaryOperatorKind.None
        };
        return LinearNumeric.TryCreate(width, width, kind, out comparison);
    }

    // Ambiguous runtime contracts are unavailable to the portable planner.
    internal static MethodSymbol? ObjectEquality(NamedTypeSymbol owner, LinearBodyMembers members)
    {
        MethodSymbol? result = null;
        foreach (var symbol in owner.GetMembers("Equals"))
        {
            if (symbol is not MethodSymbol method || !members.SupportsObjectEqualsCall(method))
                continue;
            if (result is not null)
                return null;
            result = method;
        }
        return result;
    }

    internal static MethodSymbol? TextEquality(NamedTypeSymbol owner)
    {
        MethodSymbol? result = null;
        foreach (var symbol in owner.GetMembers())
        {
            if (symbol is not MethodSymbol { IsStatic: true, MetadataName: "op_Equality", Arity: 0 } method ||
                method.Parameters is not [var left, var right] || !IsText(left) || !IsText(right) ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;
            if (result is not null)
                return null;
            result = method;
        }
        return result;
    }

    private static bool IsText(ParameterSymbol parameter) =>
        parameter.RefKind == RefKind.None && parameter.Type.GetNonNullableType().SpecialType == SpecialType.System_String;

    internal MethodSymbol? BeginText(NamedTypeSymbol owner, SyntaxNode syntax, int fail)
    {
        var equals = TextEquality(owner);
        var target = types.Capabilities;
        if (equals is null || target is null || !types.TrySignature(equals, out var signature) ||
            !target.Allows(signature) || !target.Allows(LinearInstructionKind.ReferenceIsNull) ||
            !target.Allows(LinearInstructionKind.Call) || !types.TryType(owner, false, out var storage))
            return null;

        // A null subject fails without calling the target's non-null text service.
        var slot = LinearOperands.Store(builder, locals, storage, syntax);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
        builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
        builder.Emit(LinearInstructionKind.BranchTrue, syntax, fail);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, slot);
        return equals;
    }

    internal MethodSymbol? BeginObject(NamedTypeSymbol owner, LinearBodyMembers members, TypeSymbol input,
        SyntaxNode syntax, out EmissionType storage, out int left)
    {
        storage = default;
        left = default;
        var target = types.Capabilities;
        if (target is null || !target.Allows(LinearInstructionKind.ReferenceIsNull) ||
            !target.Allows(LinearInstructionKind.BoxToObject) || !types.TryType(owner, false, out storage) ||
            ObjectEquality(owner, members) is not { } equals)
            return null;

        left = StoreObject(input, storage, syntax);
        return equals;
    }

    private int StoreObject(TypeSymbol type, EmissionType storage, SyntaxNode syntax)
    {
        if (type.IsValueType)
            builder.Add(new(LinearInstructionKind.BoxToObject, syntax, Type: type));
        return LinearOperands.Store(builder, locals, storage, syntax);
    }

    internal void FinishObject(MethodSymbol equals, EmissionType storage, int left, TypeSymbol valueType,
        bool negate, SyntaxNode syntax, int fail)
    {
        // Evaluate both operands once even when the subject is null.
        var right = StoreObject(valueType, storage, syntax);
        var nonNull = builder.DefineLabel();
        var compared = builder.DefineLabel();
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, left);
        builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, nonNull);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, right);
        builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
        builder.Emit(LinearInstructionKind.Branch, syntax, compared);
        builder.Emit(LinearInstructionKind.Label, syntax, nonNull);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, left);
        builder.Emit(LinearInstructionKind.LoadLocal, syntax, right);
        builder.Emit(LinearBodyMembers.InstanceCallKind(equals), syntax, method: equals);
        builder.Emit(LinearInstructionKind.Label, syntax, compared);
        if (negate)
            builder.Emit(LinearInstructionKind.Not, syntax);
        builder.Emit(LinearInstructionKind.BranchFalse, syntax, fail);
    }
}
