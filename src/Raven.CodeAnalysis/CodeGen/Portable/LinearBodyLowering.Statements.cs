using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearStatementEmitter
{
    bool LinearAssignmentEmitter.AssignedValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary) =>
        LowerValue(expression, expected, atStatementBoundary);

    bool LinearAssignmentEmitter.AssignmentReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
        Receiver(receiver, owner, syntax);

    bool LinearAssignmentEmitter.AssignmentPropertyReceiver(BoundExpression? receiver, MethodSymbol setter, SyntaxNode syntax) =>
        PropertyReceiver(receiver, setter, syntax);

    bool LinearAssignmentEmitter.AssignmentIndexer(BoundIndexerAccessExpression access, MethodSymbol setter) =>
        LowerIndexerReceiverAndArguments(access, setter, true);

    bool LinearAssignmentEmitter.AssignmentAddress(BoundExpression reference) =>
        LowerIndirectAddress(reference);

    SyntaxNode LinearAssignmentEmitter.AssignmentSyntax(BoundNode node) =>
        Syntax(node);

    bool LinearAssignmentEmitter.RejectAssignment(string detail, SyntaxNode syntax) =>
        Reject(detail, syntax);

    SyntaxNode LinearLocalEmitter.LocalSyntax(BoundNode node) => Syntax(node);

    bool LinearLocalEmitter.LocalInitializer(BoundExpression expression, TypeSymbol expected, bool atStatementBoundary) =>
        LowerValue(expression, expected, atStatementBoundary);

    bool LinearLocalEmitter.RejectLocal(string detail, SyntaxNode syntax) => Reject(detail, syntax);

    private bool LowerStatements(BoundStatement body, bool atStatementBoundary = true) =>
        statementLowering.Lower(ref this, body, atStatementBoundary);

    SyntaxNode LinearStatementEmitter.StatementSyntax(BoundNode node) =>
        Syntax(node);

    bool LinearStatementEmitter.StatementValue(BoundExpression expression, TypeSymbol? expected, bool boundary, bool materializeUnit) =>
        LowerValue(expression, expected, boundary, materializeUnit);

    bool LinearStatementEmitter.StatementBranch(BoundExpression condition, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary) =>
        LowerBranch(condition, target, jumpIfTrue, syntax, boundary);

    bool LinearStatementEmitter.StatementArray(BoundArrayAssignmentExpression assignment, SyntaxNode syntax, bool boundary) =>
        arrays.Store(ref this, assignment, Syntax(assignment.Left), syntax, boundary);

    bool LinearStatementEmitter.StatementTuple(BoundFieldAssignmentExpression assignment, bool boundary) =>
        LowerTupleAssignment(assignment, boundary);

    bool LinearStatementEmitter.PermitsConsoleWrite(BoundInvocationExpression call) =>
        permitsConsoleWrite(call);

    bool LinearStatementEmitter.RejectStatement(string detail, SyntaxNode syntax) =>
        Reject(detail, syntax);
}
