using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface AssignmentValueServices
{
    BoundNodeFactory Factory { get; }
    BoundExpression Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary);
    BoundExpression Value(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax);
}

internal interface ReferenceAssignmentServices : AssignmentValueServices
{
    LocalSymbol ReferenceTemp(TypeSymbol type, SyntaxNode syntax);
}

internal static class VariableAssignmentBinding
{
    internal static BoundExpression Bind(ReferenceAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression left, ExpressionSyntax syntax, ExpressionSyntax rightSyntax, SyntaxNode node,
        SyntaxKind binary, BoundExpression? supplied)
    {
        TypeSymbol type;
        switch (left)
        {
            case BoundDereferenceExpression dereference:
                if (dereference.Reference is BoundIndexerAccessExpression indexer &&
                    ElementAccessBinding.IsReadOnlyReference(indexer.Indexer))
                {
                    diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
                    return new BoundErrorExpression(dereference.ElementType, null, BoundExpressionReason.NotFound);
                }
                type = dereference.ElementType;
                break;
            case BoundLocalAccess local:
                type = local.Local.Type is RefTypeSymbol reference ? reference.ElementType : local.Local.Type;
                break;
            case BoundParameterAccess parameter:
                if (binary == SyntaxKind.None && !parameter.Parameter.IsMutable)
                    return Immutable(host, diagnostics, syntax);
                type = parameter.Parameter.RefKind is RefKind.Ref or RefKind.Out
                    ? parameter.Parameter.GetByRefElementType() : parameter.Parameter.Type;
                break;
            default:
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
        }

        var right = supplied ?? host.Right(rightSyntax, type, binary);
        if (right is BoundErrorExpression)
            return right;

        if (left is BoundDereferenceExpression target)
            return ReferenceStore(host, target.Reference, type, right, binary, rightSyntax);

        if (left is BoundLocalAccess access)
        {
            if (access.Local.Type is RefTypeSymbol)
                return ReferenceStore(host, access, type, right, binary, rightSyntax);
            if (!access.Local.IsMutable)
                return Immutable(host, diagnostics, syntax);
            var value = binary == SyntaxKind.None && right is BoundEmptyCollectionExpression
                ? host.Factory.CreateEmptyCollectionExpression(type)
                : host.Value(access, right, type, binary, rightSyntax);
            return value is BoundErrorExpression ? value : host.Factory.CreateLocalAssignmentExpression(access.Local, access, value);
        }

        var input = (BoundParameterAccess)left;
        if (binary != SyntaxKind.None && !input.Parameter.IsMutable)
            return Immutable(host, diagnostics, syntax);
        // Ref/out parameter reads already produce the element.
        var converted = host.Value(input, right, type, binary, rightSyntax);
        if (converted is BoundErrorExpression)
            return converted;
        return input.Parameter.RefKind is RefKind.Ref or RefKind.Out
            ? host.Factory.CreateByRefAssignmentExpression(input, type, converted)
            : host.Factory.CreateParameterAssignmentExpression(input.Parameter, input, converted);
    }

    private static BoundExpression Immutable(ReferenceAssignmentServices host, DiagnosticBag diagnostics, ExpressionSyntax syntax)
    {
        diagnostics.ReportThisValueIsNotMutable(syntax.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
    }

    internal static BoundExpression ReferenceStore(ReferenceAssignmentServices host, BoundExpression address,
        TypeSymbol type, BoundExpression right, SyntaxKind binary, ExpressionSyntax syntax)
    {
        // Capture computed addresses once so the read and write select the same storage.
        var capture = binary != SyntaxKind.None && address is not BoundLocalAccess
            ? host.ReferenceTemp(address.Type!, syntax) : null;
        var reference = capture is null ? address : new BoundLocalAccess(capture);
        BoundExpression input = binary == SyntaxKind.None ? reference : new BoundDereferenceExpression(reference, type);
        var value = host.Value(input, right, type, binary, syntax);
        if (value is BoundErrorExpression)
            return value;
        var store = host.Factory.CreateByRefAssignmentExpression(reference, type, value);
        if (capture is null)
            return store;
        var statements = ImmutableArray.Create<BoundStatement>(
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(capture, address)]), new BoundExpressionStatement(store));
        return new BoundBlockExpression(statements, store.UnitType);
    }
}
