using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearReceiverEmitter
{
    bool ReceiverValue(BoundExpression expression);

    bool ReceiverReference(BoundExpression expression);

    bool ReceiverArrayAddress(BoundArrayAccessExpression array);

    bool ReceiverFieldAddress(BoundExpression? receiver, FieldSymbol member, SyntaxNode syntax);

    bool ProjectsArray(ArrayTypeSymbol array, NamedTypeSymbol owner);

    bool RejectReceiver(string detail, SyntaxNode syntax);
}
