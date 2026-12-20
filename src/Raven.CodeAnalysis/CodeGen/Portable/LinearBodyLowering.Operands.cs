using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering
{
    private bool LowerTypedNull(TypeSymbol type, SyntaxNode syntax)
    {
        if (!type.IsReferenceType || !TryType(type, false, out var target) || capabilities?.Allows(target) == false ||
            capabilities?.Allows(LinearInstructionKind.DefaultValue) == false)
            return Reject("unsupported null target " + type.ToDisplayString(), syntax);
        instructions.Add(new(LinearInstructionKind.DefaultValue, syntax, Type: type));
        return true;
    }

    private void ConvertNumeric(SpecialType source, SpecialType target, SyntaxNode syntax, bool isChecked = false)
        => LinearNumeric.EmitConversion(instructions, model.Compilation, source, target, syntax, isChecked);

    private bool LowerBinaryOperand(BoundExpression operand, TypeSymbol expectedType, bool atStatementBoundary = false)
    {
        if (!LowerValue(operand, atStatementBoundary: atStatementBoundary)) return false;
        // Built-in operators retain their promoted operand types even when the
        // bound operand has no explicit conversion node.
        var expected = expectedType.SpecialType;
        var actual = operand.Type.SpecialType;
        if (expected != actual && LinearNumeric.IsNumeric(expected) && LinearNumeric.IsNumeric(actual))
            ConvertNumeric(actual, expected, Syntax(operand));
        return true;
    }

    private bool SpillOperand(BoundExpression expression, TypeSymbol type, out int slot)
    {
        slot = default;
        if (!LinearOperands.TrySpillStorage(bodyTypes, type, out var storage))
            return Reject("target does not support argument spill storage", Syntax(expression));
        if (!LowerValue(expression, type, atStatementBoundary: true)) return false;
        slot = LinearOperands.Store(instructions, locals, storage, Syntax(expression));
        return true;
    }

    private bool LowerTupleAssignment(BoundFieldAssignmentExpression assignment, bool atStatementBoundary)
    {
        var syntax = Syntax(assignment);
        if (LinearTuplePath.Prepare(assignment, bodyTypes, locals, out var path) is { } detail)
            return Reject(detail, syntax);
        if (!LowerValue(assignment.Right, assignment.Field.Type, atStatementBoundary)) return false;
        path.EmitStore(instructions, locals, syntax);
        return true;
    }

    private bool LowerTupleRead(BoundExpression receiver, TupleTypeSymbol owner, FieldSymbol member, SyntaxNode syntax)
    {
        var index = LinearTuplePath.IndexOf(owner, member);
        if (index < 0) return Reject("unknown structural tuple element", syntax);
        if (!LowerValue(receiver)) return false;
        instructions.Add(new(LinearInstructionKind.LoadTupleElement, syntax, index, Type: owner));
        return true;
    }

    private bool CompleteCallValue(BoundInvocationExpression call, bool materializeUnit)
    {
        // Callable ABI and expression type are separate: an ordinary unit method
        // returns no stack value, but a consumed unit expression needs its selected
        // nominal default. Statement/discard contexts retain the no-result ABI.
        if (materializeUnit && !ReturnsValue(call.Method) && call.Type is UnitTypeSymbol)
            return LowerValue(new BoundUnitExpression(call.Type));
        return true;
    }
}
