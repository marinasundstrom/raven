using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearReferenceEmitter
{
    SyntaxNode ReferenceSyntax(BoundExpression expression);

    bool PointerValue(BoundExpression expression);

    bool ArrayAddress(BoundArrayAccessExpression access);

    bool FieldReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax);

    bool RejectReference(string detail, SyntaxNode syntax);
}
