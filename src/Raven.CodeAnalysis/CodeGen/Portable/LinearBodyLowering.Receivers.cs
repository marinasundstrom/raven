using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearReceiverEmitter
{
    private bool PropertyReceiver(BoundExpression? receiver, MethodSymbol accessor, SyntaxNode syntax) =>
        receivers.Property(ref this, receiver, accessor, syntax);

    private bool TemporaryReceiver(BoundExpression receiver, SyntaxNode syntax) =>
        receivers.Temporary(ref this, receiver, syntax);

    private bool Receiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
        receivers.Lower(ref this, receiver, owner, syntax);

    private bool LowerIndexerReceiverAndArguments(BoundIndexerAccessExpression access, MethodSymbol accessor, bool setter) =>
        receivers.Indexer(ref this, access, accessor, setter, Syntax(access));

    bool LinearReceiverEmitter.ReceiverValue(BoundExpression expression) => LowerValue(expression);

    bool LinearReceiverEmitter.ReceiverReference(BoundExpression expression) => LowerReference(expression);

    bool LinearReceiverEmitter.ReceiverArrayAddress(BoundArrayAccessExpression array) =>
        arrays.Read(ref this, array, Syntax(array), address: true);

    bool LinearReceiverEmitter.ReceiverFieldAddress(BoundExpression? receiver, FieldSymbol member, SyntaxNode syntax) =>
        FieldAddress(receiver, member, syntax);

    bool LinearReceiverEmitter.ProjectsArray(ArrayTypeSymbol array, NamedTypeSymbol owner) =>
        owner.TypeKind == TypeKind.Interface &&
        model.Compilation.ClassifyConversion(array, owner, includeUserDefined: false) is { IsImplicit: true, IsReference: true } ||
        model.Compilation.IsRuntimeArrayShape(owner) && owner.TypeArguments.Length == 1 &&
        SymbolEqualityComparer.Default.Equals(array.ElementType, owner.TypeArguments[0]);

    bool LinearReceiverEmitter.RejectReceiver(string detail, SyntaxNode syntax) => Reject(detail, syntax);
}
