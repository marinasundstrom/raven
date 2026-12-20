using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearOperandEmitter
{
    SyntaxNode OperandSyntax(BoundExpression expression);

    bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary);

    bool RejectOperand(string detail, SyntaxNode syntax);
}
