using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : AddressServices
{
    bool AddressServices.UnsafeAllowed => IsUnsafeEnabled;
    TypeSymbol AddressServices.ErrorType => Compilation.ErrorTypeSymbol;
    BoundErrorExpression AddressServices.InvalidAddress(BoundExpressionReason reason) => ErrorExpression(reason: reason);
    bool AddressServices.CanWriteField(BoundFieldAccess storage, SyntaxNode syntax)
        => CanAssignToField(storage.Field, storage.Receiver, syntax);
    // Pin actual storage. A written pointer type can instead erase unit to void.
    TypeSymbol AddressServices.StoragePointer(TypeSymbol element) => Compilation.CreatePointerTypeSymbol(element);
    Conversion AddressServices.AddressConversion(TypeSymbol source, TypeSymbol target)
        => Compilation.ClassifyConversion(source, target, includeUserDefined: false);

    protected BoundExpression BindByRefInvocationArgument(BoundExpression operand, RefKind refKind, SyntaxNode syntax)
        => AddressBinding.BindArgument(this, _diagnostics, operand, refKind, syntax);
}
