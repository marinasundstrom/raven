using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearStatementEmitter : LinearLocalEmitter, LinearAssignmentEmitter, LinearPatternAssignmentEmitter
{
    SyntaxNode StatementSyntax(BoundNode node);

    bool StatementValue(BoundExpression expression, TypeSymbol? expected, bool boundary, bool materializeUnit);

    bool StatementBranch(BoundExpression condition, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary);

    bool StatementArray(BoundArrayAssignmentExpression assignment, SyntaxNode syntax, bool boundary);

    bool StatementTuple(BoundFieldAssignmentExpression assignment, bool boundary);

    bool PermitsConsoleWrite(BoundInvocationExpression call);

    bool RejectStatement(string detail, SyntaxNode syntax);
}
