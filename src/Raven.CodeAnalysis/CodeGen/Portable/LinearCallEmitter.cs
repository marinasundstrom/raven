using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearCallEmitter : LinearOperandEmitter
{
    bool CallReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax);
    bool ConstrainedReceiver(BoundExpression receiver, SyntaxNode syntax);
    bool CallReference(BoundExpression expression);
    bool SpillArgument(BoundExpression expression, TypeSymbol type, out int slot);
}
