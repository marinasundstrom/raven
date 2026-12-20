using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearOperandEmitter
{
    private bool LowerTypedNull(TypeSymbol type, SyntaxNode syntax) =>
        operands.TypedNull(ref this, type, syntax);

    private void ConvertNumeric(SpecialType source, SpecialType target, SyntaxNode syntax, bool isChecked) =>
        operands.ConvertNumeric(source, target, syntax, isChecked);

    private bool LowerBinaryOperand(BoundExpression operand, TypeSymbol expectedType, bool atStatementBoundary = false) =>
        operands.Binary(ref this, operand, expectedType, atStatementBoundary);

    private bool SpillOperand(BoundExpression expression, TypeSymbol type, out int slot) =>
        operands.Spill(ref this, expression, type, out slot);

    private bool LowerTupleAssignment(BoundFieldAssignmentExpression assignment, bool atStatementBoundary) =>
        operands.AssignTuple(ref this, assignment, atStatementBoundary);

    private bool LowerTupleRead(BoundExpression receiver, TupleTypeSymbol owner, FieldSymbol member, SyntaxNode syntax) =>
        operands.ReadTuple(ref this, receiver, owner, member, syntax);

    private bool CompleteCallValue(BoundInvocationExpression call, bool materializeUnit) =>
        operands.CompleteCall(ref this, call, materializeUnit);

    SyntaxNode LinearOperandEmitter.OperandSyntax(BoundExpression expression) => Syntax(expression);

    bool LinearOperandEmitter.OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary) =>
        LowerValue(expression, expected, atStatementBoundary);

    bool LinearOperandEmitter.RejectOperand(string detail, SyntaxNode syntax) => Reject(detail, syntax);
}
