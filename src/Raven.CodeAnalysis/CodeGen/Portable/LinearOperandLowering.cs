using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct LinearOperandLowering(LinearBodyTypes types, LinearBodyLocals locals,
    LinearBodyBuilder builder, IntrinsicTypeServices services)
{
    internal bool TypedNull<T>(ref T emitter, TypeSymbol input, SyntaxNode syntax) where T : LinearOperandEmitter
    {
        var target = types.Capabilities;
        if (!input.IsReferenceType || !types.TryType(input, false, out var storage) || target?.Allows(storage) == false ||
            target?.Allows(LinearInstructionKind.DefaultValue) == false)
            return emitter.RejectOperand("unsupported null target " + input.ToDisplayString(), syntax);
        builder.Add(new(LinearInstructionKind.DefaultValue, syntax, Type: input));
        return true;
    }

    internal void ConvertNumeric(SpecialType source, SpecialType target, SyntaxNode syntax, bool isChecked)
        => LinearNumeric.EmitConversion(builder, services, source, target, syntax, isChecked);

    internal bool Convert<T>(ref T emitter, BoundConversionExpression node, LinearBodyMembers members, CompilationConversionServices context,
        SyntaxNode syntax, bool boundary) where T : LinearOperandEmitter
    {
        if (node.Type is not { } destination)
            return emitter.RejectOperand("conversion requires a destination type", syntax);
        if (node.Expression.Type is not { } source)
            return emitter.RejectOperand("conversion requires a source type", syntax);

        var kind = new LinearConversions(types, members, context).Classify(node, source, destination);
        if (kind == LinearConversionKind.Unsupported)
            return emitter.RejectOperand("lowered expression BoundConversionExpression (" + source.ToDisplayString() + " -> " +
                destination.ToDisplayString() + (node.IsBoxing ? "; boxing" : "") + ")", syntax);
        if (kind == LinearConversionKind.TypedNull)
            return TypedNull(ref emitter, destination, syntax);
        if (!emitter.OperandValue(node.Expression, null, boundary)) return false;

        switch (kind)
        {
            case LinearConversionKind.Identity:
                break;
            case LinearConversionKind.UserCall:
                builder.Emit(LinearInstructionKind.Call, syntax, method: node.MethodSymbol);
                break;
            case LinearConversionKind.ValueUnpack:
                builder.Add(new(LinearInstructionKind.ValueUnpack, syntax, Type: destination));
                break;
            case LinearConversionKind.Box:
            case LinearConversionKind.BoxAndConvert:
                builder.Add(new(LinearInstructionKind.BoxToObject, syntax, Type: source));
                if (kind == LinearConversionKind.BoxAndConvert)
                    builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: destination));
                break;
            case LinearConversionKind.Unbox:
                builder.Add(new(LinearInstructionKind.UnboxAny, syntax, Type: destination));
                break;
            case LinearConversionKind.Reference:
                builder.Add(new(LinearInstructionKind.ReferenceConvert, syntax, Type: destination));
                break;
            case LinearConversionKind.EnumFromInt32:
                builder.Add(new(LinearInstructionKind.EnumFromInt32, syntax, Type: destination));
                break;
            case LinearConversionKind.EnumToInt32:
                builder.Add(new(LinearInstructionKind.EnumToInt32, syntax, Type: source));
                break;
            case LinearConversionKind.IntegerToPointer:
            case LinearConversionKind.PointerCast:
                if (kind == LinearConversionKind.IntegerToPointer)
                    ConvertNumeric(source.SpecialType, SpecialType.System_UIntPtr, syntax, node.IsChecked);
                builder.Add(new(LinearInstructionKind.PointerCast, syntax, Type: destination));
                break;
            case LinearConversionKind.PointerToInteger:
                ConvertNumeric(SpecialType.System_UIntPtr, destination.SpecialType, syntax, node.IsChecked);
                break;
            case LinearConversionKind.Numeric:
                ConvertNumeric(source.SpecialType, destination.SpecialType, syntax, node.IsChecked);
                break;
            default:
                return emitter.RejectOperand("unsupported conversion", syntax);
        }
        return true;
    }

    internal bool Binary<T>(ref T emitter, BoundExpression operand, TypeSymbol expectedType, bool atStatementBoundary) where T : LinearOperandEmitter
    {
        if (operand.Type is not { } input)
            return emitter.RejectOperand("operator operand requires a type", emitter.OperandSyntax(operand));
        if (!emitter.OperandValue(operand, null, atStatementBoundary)) return false;
        // Built-in operators can promote operands without an explicit conversion node.
        var expected = expectedType.SpecialType;
        var actual = input.SpecialType;
        if (expected != actual && LinearNumeric.IsNumeric(expected) && LinearNumeric.IsNumeric(actual))
            ConvertNumeric(actual, expected, emitter.OperandSyntax(operand), false);
        return true;
    }

    internal bool Spill<T>(ref T emitter, BoundExpression expression, TypeSymbol input, out int slot) where T : LinearOperandEmitter
    {
        slot = default;
        if (!LinearOperands.TrySpillStorage(types, input, out var storage))
            return emitter.RejectOperand("target does not support argument spill storage", emitter.OperandSyntax(expression));
        if (!emitter.OperandValue(expression, input, true)) return false;
        slot = LinearOperands.Store(builder, locals, storage, emitter.OperandSyntax(expression));
        return true;
    }

    internal bool AssignTuple<T>(ref T emitter, BoundFieldAssignmentExpression assignment, bool atStatementBoundary) where T : LinearOperandEmitter
    {
        var syntax = emitter.OperandSyntax(assignment);
        if (LinearTuplePath.Prepare(assignment, types, locals, out var path) is { } detail)
            return emitter.RejectOperand(detail, syntax);
        if (!emitter.OperandValue(assignment.Right, assignment.Field.Type, atStatementBoundary)) return false;
        path.EmitStore(builder, locals, syntax);
        return true;
    }

    internal bool ReadTuple<T>(ref T emitter, BoundExpression receiver, TupleTypeSymbol owner, FieldSymbol member, SyntaxNode syntax) where T : LinearOperandEmitter
    {
        var index = LinearTuplePath.IndexOf(owner, member);
        if (index < 0) return emitter.RejectOperand("unknown structural tuple element", syntax);
        if (!emitter.OperandValue(receiver, null, false)) return false;
        builder.Add(new(LinearInstructionKind.LoadTupleElement, syntax, index, Type: owner));
        return true;
    }

    internal bool CompleteCall<T>(ref T emitter, BoundInvocationExpression call, bool materializeUnit) where T : LinearOperandEmitter
    {
        // Only a consumed unit expression needs a value after a no-result call.
        if (materializeUnit && call.Type is UnitTypeSymbol result && !types.ReturnsValue(call.Method))
            return emitter.OperandValue(new BoundUnitExpression(result), null, false);
        return true;
    }
}
