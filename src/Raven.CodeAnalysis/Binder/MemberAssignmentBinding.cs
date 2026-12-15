using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MemberAssignmentServices
{
    BoundNodeFactory Factory { get; }
    BoundExpression Right(ExpressionSyntax syntax, TypeSymbol target);
    BoundExpression ConvertInput(BoundExpression value, TypeSymbol input, TypeSymbol storage, ExpressionSyntax syntax);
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
        BoundExpression left, SyntaxNode leftSyntax, ExpressionSyntax right, BoundExpression? supplied)
    {
        var receiver = Receiver(left);
        return left.Symbol switch
        {
            FieldSymbol storage => FieldStore(host, diagnostics, receiver, storage, leftSyntax, right, supplied),
            PropertySymbol property => PropertyStore(host, diagnostics, left, receiver, property, leftSyntax, right, supplied),
            _ => host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound)
        };
    }

    private static BoundExpression FieldStore(MemberAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression? receiver, FieldSymbol storage, SyntaxNode leftSyntax,
        ExpressionSyntax right, BoundExpression? supplied)
    {
        var type = storage.Type;
        if (storage.IsConst)
        {
            diagnostics.ReportThisValueIsNotMutable(leftSyntax.GetLocation());
            return new BoundErrorExpression(type, null, BoundExpressionReason.NotFound);
        }
        var input = NullableMetadataFacts.GetInputType(storage, type);
        var value = supplied ?? host.Right(right, input);
        if (value is BoundErrorExpression)
            return value;
        if (!host.CanWrite(storage, receiver, leftSyntax))
            return new BoundErrorExpression(type, storage, BoundExpressionReason.NotFound);
        var converted = Convert(host, value, input, type, right);
        return converted is BoundErrorExpression ? converted : host.Factory.CreateFieldAssignmentExpression(receiver, storage, converted);
    }

    private static BoundExpression PropertyStore(MemberAssignmentServices host, DiagnosticBag diagnostics,
        BoundExpression left, BoundExpression? receiver, PropertySymbol property, SyntaxNode leftSyntax,
        ExpressionSyntax right, BoundExpression? supplied)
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

        var type = property.Type;
        var input = NullableMetadataFacts.GetInputType(property, type);
        var value = supplied ?? host.Right(right, input);
        var converted = Convert(host, value, input, type, right);
        if (converted is BoundErrorExpression)
            return converted;
        if (backing is not null)
        {
            if (!host.CanWrite(backing, receiver, leftSyntax))
                return new BoundErrorExpression(backing.Type, backing, BoundExpressionReason.NotFound);
            return host.Factory.CreateFieldAssignmentExpression(receiver, backing, converted);
        }
        return host.Factory.CreatePropertyAssignmentExpression(receiver, property, converted);
    }

    private static BoundExpression Convert(MemberAssignmentServices host, BoundExpression value,
        TypeSymbol input, TypeSymbol storage, ExpressionSyntax syntax) => value switch
        {
            BoundErrorExpression => value,
            BoundEmptyCollectionExpression => host.Factory.CreateEmptyCollectionExpression(storage),
            _ => host.ConvertInput(value, input, storage, syntax)
        };
}
