using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : MemberAssignmentServices
{
    BoundExpression MemberAssignmentServices.ConvertInput(BoundExpression value, TypeSymbol input,
        TypeSymbol storage, ExpressionSyntax syntax)
    {
        if (storage.TypeKind == TypeKind.Error || !ShouldAttemptConversion(value))
            return value;

        var right = BindLambdaToDelegateIfNeeded(value, input);
        if (!IsAssignable(input, right, out var conversion))
        {
            ReportCannotAssignFromTypeToType(right.Type, input, syntax.GetLocation());
            return new BoundErrorExpression(storage, null, BoundExpressionReason.TypeMismatch);
        }
        return ApplyConversion(right, storage, conversion, syntax);
    }

    bool MemberAssignmentServices.CanWrite(FieldSymbol member, BoundExpression? receiver, SyntaxNode syntax) =>
        CanAssignToField(member, receiver, syntax);

    bool MemberAssignmentServices.InvalidInit(PropertySymbol property, BoundExpression? receiver) =>
        property.SetMethod?.MethodKind == MethodKind.InitOnly && !MemberWriteAccess.CanInitialize(_containingSymbol, property, receiver);

    bool MemberAssignmentServices.HasSetter(PropertySymbol property, BoundExpression? receiver) =>
        HasAccessibleAssignmentSetter(property, receiver);

    FieldSymbol? MemberAssignmentServices.FieldOnly(PropertySymbol property) =>
        MemberWriteAccess.FieldOnly(property);

    FieldSymbol? MemberAssignmentServices.WritableBacking(PropertySymbol property, BoundExpression left) =>
        MemberWriteAccess.WritableBacking(_containingSymbol, property, GetReceiver(left));
}
