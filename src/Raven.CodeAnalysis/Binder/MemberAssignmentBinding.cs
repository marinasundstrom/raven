using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MemberAssignmentServices : AssignmentValueServices, RefinementServices
{
    BoundExpression ConvertInput(BoundExpression value, TypeSymbol input, TypeSymbol storage, ExpressionSyntax syntax);
    bool CanRead(PropertySymbol property, SyntaxNode syntax);
    bool CanWrite(FieldSymbol member, BoundExpression? receiver, SyntaxNode syntax);
    bool InvalidInit(PropertySymbol property, BoundExpression? receiver);
    bool HasSetter(PropertySymbol property, BoundExpression? receiver);
    FieldSymbol? FieldOnly(PropertySymbol property);
    FieldSymbol? WritableBacking(PropertySymbol property, BoundExpression left);
}

internal static class MemberAssignmentBinding
{
    internal static BoundExpression? Receiver(BoundExpression left) => left switch
    {
        BoundMemberAccessExpression member => member.Receiver,
        BoundFieldAccess storage => storage.Receiver,
        BoundPropertyAccess => null,
        _ => left
    };

    internal static BoundExpression Bind(MemberAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression left, SyntaxNode leftSyntax, ExpressionSyntax right, BoundExpression? supplied, SyntaxKind binary = SyntaxKind.None)
    {
        var receiver = Receiver(left);
        return left.Symbol switch
        {
            FieldSymbol storage => FieldStore(host, diagnostics, left, receiver, storage, leftSyntax, right, supplied, binary),
            PropertySymbol property => PropertyStore(host, diagnostics, left, receiver, property, leftSyntax, right, supplied, binary),
            _ => host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound)
        };
    }

    private static BoundExpression FieldStore(MemberAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression left, BoundExpression? receiver, FieldSymbol storage, SyntaxNode leftSyntax,
        ExpressionSyntax right, BoundExpression? supplied, SyntaxKind binary)
    {
        var type = storage.Type;
        if (storage.IsConst)
        {
            diagnostics.ReportThisValueIsNotMutable(leftSyntax.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.NotFound);
        }
        var input = binary == SyntaxKind.None ? NullableMetadataFacts.GetInputType(storage, type) : type;
        var value = supplied ?? host.Right(right, input, binary);
        if (value is BoundErrorExpression)
            return value;
        if (!host.CanWrite(storage, receiver, leftSyntax))
            return new BoundErrorExpression(type, storage, BoundExpressionReason.NotFound);
        var converted = binary == SyntaxKind.None
            ? Convert(host, value, input, type, right)
            : host.Value(left is BoundPointerMemberAccessExpression or BoundFieldAccess ? left : new BoundFieldAccess(receiver, storage),
                value, type, binary, right);
        if (converted is not BoundErrorExpression)
            host.CheckImportedRange(storage, type, converted, right);
        return converted is BoundErrorExpression ? converted : host.Factory.CreateFieldAssignmentExpression(receiver, storage, converted);
    }

    private static BoundExpression PropertyStore(MemberAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression left, BoundExpression? receiver, PropertySymbol property, SyntaxNode leftSyntax,
        ExpressionSyntax right, BoundExpression? supplied, SyntaxKind binary)
    {
        if (host.InvalidInit(property, receiver))
        {
            diagnostics.ReportPropertyOrIndexerCannotBeAssignedIsReadOnly(property.Name, leftSyntax.GetLocation());
            return new BoundErrorExpression(property.Type, property, BoundExpressionReason.UnsupportedOperation);
        }
        var backing = host.FieldOnly(property);
        if (backing is null && !host.HasSetter(property, receiver))
        {
            backing = host.WritableBacking(property, left);
            if (backing is null)
            {
                diagnostics.ReportPropertyOrIndexerCannotBeAssignedIsReadOnly(property.Name, leftSyntax.GetLocation());
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
            }
        }

        if (binary != SyntaxKind.None && backing is null && !host.CanRead(property, leftSyntax))
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.Inaccessible);

        var type = property.Type;
        var input = binary == SyntaxKind.None ? NullableMetadataFacts.GetInputType(property, type) : type;
        var value = supplied ?? host.Right(right, input, binary);
        if (value is BoundErrorExpression)
            return value;
        if (binary == SyntaxKind.None)
        {
            value = Convert(host, value, input, type, right);
            if (value is BoundErrorExpression)
                return value;
        }
        if (backing is not null && !host.CanWrite(backing, receiver, leftSyntax))
            return new BoundErrorExpression(backing.Type, backing, BoundExpressionReason.NotFound);
        if (binary != SyntaxKind.None)
        {
            BoundExpression read = backing is not null
                ? new BoundFieldAccess(receiver, backing)
                : left is BoundMemberAccessExpression ? left : new BoundMemberAccessExpression(receiver, property);
            value = host.Value(read, value, type, binary, right);
            if (value is BoundErrorExpression)
                return value;
        }
        host.CheckImportedRange(property, type, value, right);
        return backing is not null
            ? host.Factory.CreateFieldAssignmentExpression(receiver, backing, value)
            : host.Factory.CreatePropertyAssignmentExpression(receiver, property, value);
    }

    private static BoundExpression Convert(MemberAssignmentServices host, BoundExpression value,
        TypeSymbol input, TypeSymbol storage, ExpressionSyntax syntax) => value switch
        {
            BoundEmptyCollectionExpression => host.Factory.CreateEmptyCollectionExpression(storage),
            _ => host.ConvertInput(value, input, storage, syntax)
        };
}
