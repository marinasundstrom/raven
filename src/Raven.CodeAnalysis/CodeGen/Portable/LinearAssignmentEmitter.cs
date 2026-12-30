using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearAssignmentEmitter
{
    bool AssignedValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary);

    bool AssignmentReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax);

    bool AssignmentPropertyReceiver(BoundExpression? receiver, MethodSymbol setter, SyntaxNode syntax);

    bool AssignmentIndexer(BoundIndexerAccessExpression access, MethodSymbol setter);

    bool AssignmentAddress(BoundExpression reference);

    SyntaxNode AssignmentSyntax(BoundNode node);

    bool RejectAssignment(string detail, SyntaxNode syntax);
}
