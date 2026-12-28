using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface AddressServices
{
    bool UnsafeAllowed { get; }
    TypeSymbol ErrorType { get; }
    BoundErrorExpression InvalidAddress(BoundExpressionReason reason);
    bool CanWriteField(BoundFieldAccess storage, SyntaxNode syntax);
    TypeSymbol StoragePointer(TypeSymbol element);
    Conversion AddressConversion(TypeSymbol source, TypeSymbol target);
}

internal static class AddressBinding
{
    private static bool RejectRefinedFieldReference(BoundExpression operand, SyntaxNode syntax, DiagnosticBag diagnostics)
    {
        if (operand.Symbol is not FieldSymbol field ||
            Compilation.GetSignatureRange(field.GetAttributes()) is null && Compilation.GetInt32RangeRefinement(field.Type) is null)
            return false;
        diagnostics.Report(Diagnostic.Create(Compilation.RefinedFieldReference, syntax.GetLocation(), field.Name));
        return true;
    }

    internal static BoundExpression BindAddress(AddressServices host, BoundExpression operand, SyntaxNode syntax, DiagnosticBag diagnostics)
    {
        if (RejectRefinedFieldReference(operand, syntax, diagnostics))
            return host.InvalidAddress(BoundExpressionReason.ArgumentBindingFailed);
        return operand switch
        {
            BoundErrorExpression => operand,
            BoundLocalAccess or BoundParameterAccess or BoundFieldAccess or
                BoundMemberAccessExpression { Member: FieldSymbol } or
                BoundArrayAccessExpression or BoundSelfExpression => new BoundAddressOfExpression(operand),
            _ => host.InvalidAddress(BoundExpressionReason.ArgumentBindingFailed),
        };
    }

    internal static BoundExpression BindFixed(AddressServices host, DiagnosticBag diagnostics,
        BoundExpression operand, PrefixOperatorExpressionSyntax syntax)
    {
        if (!host.UnsafeAllowed)
        {
            diagnostics.ReportPointerOperationRequiresUnsafe(syntax.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.OtherError);
        }

        if (!IsInsideUseDeclarationInitializer(syntax))
        {
            diagnostics.ReportFixedExpressionRequiresUseInitializer(syntax.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.OtherError);
        }

        if (operand is not BoundAddressOfExpression addressOf)
        {
            diagnostics.ReportFixedExpressionRequiresAddressOfOperand(syntax.Expression.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.OtherError);
        }

        var pointerType = host.StoragePointer(addressOf.ReferencedType);
        var conversion = host.AddressConversion(addressOf.Type!, pointerType);
        return new BoundConversionExpression(addressOf, pointerType, conversion);
    }

    private static bool IsInsideUseDeclarationInitializer(SyntaxNode syntax)
    {
        for (SyntaxNode? current = syntax; current is not null; current = current.Parent)
        {
            if (current is EqualsValueClauseSyntax equalsValue &&
                equalsValue.Parent is VariableDeclaratorSyntax declarator &&
                declarator.Parent is VariableDeclarationSyntax declaration &&
                declaration.Parent is UseDeclarationStatementSyntax)
            {
                return true;
            }
        }

        return false;
    }

    internal static BoundExpression BindArgument(AddressServices host, DiagnosticBag diagnostics,
        BoundExpression operand, RefKind refKind, SyntaxNode syntax)
    {
        if (!refKind.IsByRef)
            return operand;

        if (operand is BoundErrorExpression)
            return operand;

        if (refKind is RefKind.Ref or RefKind.Out)
        {
            if (RejectRefinedFieldReference(operand, syntax, diagnostics))
                return host.InvalidAddress(BoundExpressionReason.ArgumentBindingFailed);
            switch (operand)
            {
                case BoundLocalAccess { Local.IsMutable: false }:
                case BoundParameterAccess { Parameter.IsMutable: false }:
                    diagnostics.ReportThisValueIsNotMutable(syntax.GetLocation());
                    return host.InvalidAddress(BoundExpressionReason.ArgumentBindingFailed);
            }
        }

        if (operand is BoundFieldAccess storage && !host.CanWriteField(storage, syntax))
            return new BoundErrorExpression(storage.Type ?? host.ErrorType, storage.Field, BoundExpressionReason.ArgumentBindingFailed);

        return BindAddress(host, operand, syntax, diagnostics);
    }

    internal static BoundExpression BindDereference(AddressServices host, DiagnosticBag diagnostics,
        BoundExpression operand, PrefixOperatorExpressionSyntax syntax)
    {
        if (operand is BoundErrorExpression)
            return operand;

        var operandType = operand.Type ?? host.ErrorType;
        if (operandType is not RefTypeSymbol && !host.UnsafeAllowed)
        {
            diagnostics.ReportPointerOperationRequiresUnsafe(syntax.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.UnsupportedOperation);
        }

        var elementType = operandType switch
        {
            PointerTypeSymbol pointer => pointer.PointedAtType,
            AddressTypeSymbol address => address.ReferencedType,
            RefTypeSymbol refType => refType.ElementType,
            _ => null,
        };

        if (elementType is null)
        {
            diagnostics.ReportDereferenceRequiresPointerOrByRef(
                operandType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                syntax.GetLocation());
            return host.InvalidAddress(BoundExpressionReason.TypeMismatch);
        }

        return new BoundDereferenceExpression(operand, elementType);
    }
}
