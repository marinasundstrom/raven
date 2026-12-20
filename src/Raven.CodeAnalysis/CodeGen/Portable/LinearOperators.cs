using Raven.CodeAnalysis.Syntax;

using OperatorKind = Raven.CodeAnalysis.BinaryOperatorKind;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearOperators(LinearBodyTypes types, LinearBodyMembers members,
    LinearBodyLocals locals, LinearBodyBuilder builder)
{
    internal bool Unary<T>(ref T emitter, BoundUnaryExpression unary, SyntaxNode syntax, bool boundary) where T : LinearOperatorEmitter
    {
        var op = unary.Operator;
        var kind = op.OperatorKind;
        if (kind == BoundUnaryOperatorKind.CheckedUnaryMinus &&
            op.ResultType.SpecialType is SpecialType.System_Int32 or SpecialType.System_Int64)
        {
            var wide = op.ResultType.SpecialType == SpecialType.System_Int64;
            // Checked multiplication by -1 traps at the same minimum and keeps the stack empty for the operand.
            if (boundary && types.Capabilities?.Allows(LinearInstructionKind.CheckedMultiply) == true)
            {
                if (!emitter.NumericOperand(unary.Operand, op.ResultType, true)) return false;
                if (wide) builder.Add(new(LinearInstructionKind.Constant64, syntax, Long: -1));
                else builder.Emit(LinearInstructionKind.Constant, syntax, -1);
                builder.Emit(LinearInstructionKind.CheckedMultiply, syntax);
                return true;
            }
            builder.Emit(wide ? LinearInstructionKind.Constant64 : LinearInstructionKind.Constant, syntax);
            if (!emitter.NumericOperand(unary.Operand, op.ResultType, false)) return false;
            builder.Emit(LinearInstructionKind.CheckedSubtract, syntax);
            return true;
        }

        if (kind != BoundUnaryOperatorKind.LogicalNot &&
            (op.OperandType.SpecialType is not (SpecialType.System_Int32 or SpecialType.System_Int64 or SpecialType.System_Single or SpecialType.System_Double) ||
             kind is not (BoundUnaryOperatorKind.UnaryPlus or BoundUnaryOperatorKind.UnaryMinus or BoundUnaryOperatorKind.BitwiseNot)))
            return emitter.RejectOperator("lowered expression BoundUnaryExpression", syntax);
        if (!emitter.OperatorValue(unary.Operand, boundary)) return false;
        if (kind != BoundUnaryOperatorKind.UnaryPlus)
            builder.Emit(kind switch
            {
                BoundUnaryOperatorKind.LogicalNot => LinearInstructionKind.Not,
                BoundUnaryOperatorKind.UnaryMinus => LinearInstructionKind.Negate,
                _ => LinearInstructionKind.Complement
            }, syntax);
        return true;
    }

    private bool Supports(TypeSymbol? type) => type is not null && types.TryType(type, false, out var storage) &&
        types.Capabilities?.Allows(storage) == true;

    internal bool Binary<T>(ref T emitter, BoundBinaryExpression binary, SyntaxNode syntax, bool boundary) where T : LinearOperatorEmitter
    {
        var op = binary.Operator;
        var target = types.Capabilities;
        var left = binary.Left;
        var right = binary.Right;
        if (op.MethodSymbol is { } method)
        {
            if (!method.IsStatic || method.Parameters is not [{ RefKind: RefKind.None }, { RefKind: RefKind.None }] ||
                !types.TrySignature(method, out var signature) || !members.SupportsTypeArguments(method) ||
                target?.Allows(signature) == false)
                return emitter.RejectOperator("lowered expression BoundBinaryExpression", syntax);
            return emitter.OperatorValue(new BoundInvocationExpression(method, [left, right]), boundary);
        }

        var kind = op.OperatorKind;
        var equality = kind is OperatorKind.Equality or OperatorKind.Inequality;
        if (equality && left.Type?.SpecialType == SpecialType.System_Char && right.Type?.SpecialType == SpecialType.System_Char &&
            emitter.GraphemeOwner is { } owner)
        {
            if (!LinearGrapheme.TryComparison(types, members, owner, out var test))
                return emitter.RejectOperator("grapheme equality contract unavailable", syntax);
            if (!emitter.OperatorValue(left, boundary)) return false;
            test.EmitReceiver(builder, locals, syntax);
            if (!emitter.OperatorValue(right, false)) return false;
            builder.Emit(LinearInstructionKind.ValueInstanceCall, syntax, method: test.Method);
            if (kind == OperatorKind.Inequality) builder.Emit(LinearInstructionKind.Not, syntax);
            return true;
        }

        if (kind is OperatorKind.LogicalAnd or OperatorKind.LogicalOr &&
            op.LeftType.SpecialType == SpecialType.System_Boolean && op.RightType.SpecialType == SpecialType.System_Boolean)
        {
            // Branch on the whole expression so successful pattern bindings reach the right operand.
            var shortcut = builder.DefineLabel();
            var done = builder.DefineLabel();
            var isOr = kind == OperatorKind.LogicalOr;
            if (!emitter.LogicalBranch(binary, shortcut, isOr, syntax, boundary)) return false;
            builder.Emit(LinearInstructionKind.Boolean, syntax, isOr ? 0 : 1);
            builder.Emit(LinearInstructionKind.Branch, syntax, done);
            builder.Emit(LinearInstructionKind.Label, syntax, shortcut);
            builder.Emit(LinearInstructionKind.Boolean, syntax, isOr ? 1 : 0);
            builder.Emit(LinearInstructionKind.Label, syntax, done);
            return true;
        }

        if (equality && target?.Allows(LinearInstructionKind.ReferenceIsNull) == true &&
            LinearConstantPattern.ComparedWithNull(left, right) is { } reference)
        {
            if (reference.Type?.IsReferenceType != true || !Supports(reference.Type))
                return emitter.RejectOperator("null comparison requires a supported reference", syntax);
            if (!emitter.OperatorValue(reference, boundary)) return false;
            builder.Emit(LinearInstructionKind.ReferenceIsNull, syntax);
            if (kind == OperatorKind.Inequality) builder.Emit(LinearInstructionKind.Not, syntax);
            return true;
        }

        var comparison = equality || kind is OperatorKind.LessThan or OperatorKind.GreaterThan or
            OperatorKind.LessThanOrEqual or OperatorKind.GreaterThanOrEqual;
        if ((equality && target?.AllowsArrayReferenceEquality == true && left.Type is ArrayTypeSymbol && right.Type is ArrayTypeSymbol ||
            comparison && left.Type is PointerTypeSymbol && right.Type is PointerTypeSymbol) &&
            Supports(left.Type) && Supports(right.Type) &&
            LinearNumeric.TryCreate(SpecialType.System_UIntPtr, SpecialType.System_UIntPtr, kind, out var address))
        {
            if (!emitter.OperatorValue(left, boundary) || !emitter.OperatorValue(right, false)) return false;
            address.Emit(builder, syntax);
            return true;
        }

        var bits = kind is OperatorKind.BitwiseAnd or OperatorKind.BitwiseOr or OperatorKind.BitwiseXor;
        if ((comparison || bits) && target?.Allows(EmissionDeclarationKind.Enum) == true &&
            left.Type is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 } enumType &&
            SymbolEqualityComparer.Default.Equals(enumType, right.Type) &&
            (!bits || SymbolEqualityComparer.Default.Equals(enumType, binary.Type)) &&
            LinearNumeric.TryCreate(SpecialType.System_Int32, SpecialType.System_Int32, kind, out var operation))
        {
            if (!emitter.OperatorValue(left, boundary)) return false;
            builder.Add(new(LinearInstructionKind.EnumToInt32, syntax, Type: enumType));
            if (!emitter.OperatorValue(right, false)) return false;
            builder.Add(new(LinearInstructionKind.EnumToInt32, syntax, Type: right.Type));
            operation.Emit(builder, syntax);
            if (bits) builder.Add(new(LinearInstructionKind.EnumFromInt32, syntax, Type: binary.Type));
            return true;
        }

        var first = op.LeftType.SpecialType;
        var second = op.RightType.SpecialType;
        if (!LinearNumeric.TryCreate(first, second, kind, out var numeric))
            return emitter.RejectOperator(first == second && LinearNumeric.IsNumeric(first)
                ? "binary operator " + kind : "lowered expression BoundBinaryExpression", syntax);
        if (!emitter.NumericOperand(left, op.LeftType, boundary) || !emitter.NumericOperand(right, op.RightType, false))
            return false;
        numeric.Emit(builder, syntax);
        return true;
    }
}
