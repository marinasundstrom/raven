using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearReferenceEmitter
{
    private bool FieldAddress(BoundExpression? receiver, FieldSymbol field, SyntaxNode syntax) =>
        references.FieldAddress(ref this, receiver, field, syntax);

    private bool LowerIndirectAddress(BoundExpression expression) => references.Indirect(ref this, expression);

    private bool LowerReference(BoundExpression expression) => references.Lower(ref this, expression);

    SyntaxNode LinearReferenceEmitter.ReferenceSyntax(BoundExpression expression) => Syntax(expression);

    bool LinearReferenceEmitter.PointerValue(BoundExpression expression) => LowerValue(expression);

    bool LinearReferenceEmitter.ArrayAddress(BoundArrayAccessExpression access) =>
        arrays.Read(ref this, access, Syntax(access), address: true);

    bool LinearReferenceEmitter.FieldReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
        Receiver(receiver, owner, syntax);

    bool LinearReferenceEmitter.RejectReference(string detail, SyntaxNode syntax) => Reject(detail, syntax);
}
