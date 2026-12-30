using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : IncrementServices
{
    BoundExpression MemberAssignmentServices.ConvertInput(BoundExpression value, TypeSymbol input,
        TypeSymbol storage, ExpressionSyntax syntax)
        => ConvertAssignmentInput(value, input, storage, syntax, bindLambda: true);

    bool MemberAssignmentServices.CanRead(PropertySymbol property, SyntaxNode syntax)
    {
        if (property.GetMethod is { } getter)
            return EnsureMemberAccessible(getter, syntax.GetLocation(), "getter");
        _diagnostics.ReportPropertyCannotBeReadWithoutGetter(property.Name, syntax.GetLocation());
        return false;
    }

    bool MemberAssignmentServices.CanWrite(FieldSymbol member, BoundExpression? receiver, SyntaxNode syntax) =>
        CanAssignToField(member, receiver, syntax);

    bool MemberAssignmentServices.InvalidInit(PropertySymbol property, BoundExpression? receiver) =>
        property.SetMethod?.MethodKind == MethodKind.InitOnly && !MemberWriteAccess.CanInitialize(_containingSymbol, property, receiver);

    bool MemberAssignmentServices.HasSetter(PropertySymbol property, BoundExpression? receiver) =>
        MemberWriteAccess.HasSetter(this, property, receiver);

    FieldSymbol? MemberAssignmentServices.FieldOnly(PropertySymbol property) =>
        MemberWriteAccess.FieldOnly(property);

    FieldSymbol? MemberAssignmentServices.WritableBacking(PropertySymbol property, BoundExpression left) =>
        MemberWriteAccess.WritableBacking(_containingSymbol, property, MemberAssignmentBinding.Receiver(left));

    private bool CanAssignToField(FieldSymbol fieldSymbol, BoundExpression? receiver, SyntaxNode syntax)
    {
        if (MemberWriteAccess.CanWriteField(_containingSymbol, fieldSymbol, receiver))
            return true;

        _diagnostics.ReportReadOnlyFieldCannotBeAssignedTo(syntax.GetLocation());
        return false;
    }

    bool IncrementServices.DiscardsStatement(ExpressionStatementSyntax statement) =>
        !IsImplicitReturnTarget(statement) || (_containingSymbol is MethodSymbol method &&
            GetReturnTargetType(method).SpecialType is SpecialType.System_Unit or SpecialType.System_Void);

    bool IncrementServices.Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda) =>
        EnsureLambdaCompatible(parameter, lambda);

    BoundInvocationExpression? IncrementServices.Invoke(MethodSymbol method, BoundArgument[] arguments,
        BoundExpression receiver, SyntaxNode syntax, SyntaxNode call)
    {
        var location = syntax.GetLocation();
        if (!EnsureMemberAccessible(method, location, GetSymbolKindForDiagnostic(method)))
            return null;
        ReportMemberUseDiagnostics(method, location);
        return new BoundInvocationExpression(method, ConvertArguments(method.Parameters, arguments, call), receiver);
    }

    LocalSymbol IncrementServices.Temporary(string name, TypeSymbol type, SyntaxNode syntax) =>
        CreateTempLocal(name, type, syntax);

    BoundExpression? IncrementServices.Unary(SyntaxKind kind, BoundExpression value, ExpressionSyntax syntax) =>
        UserDefinedOperatorBinding.Bind(this, kind, value, null, syntax.GetLocation(), syntax, null, syntax);

    TypeSymbol IncrementServices.Int32Type => Compilation.GetSpecialType(SpecialType.System_Int32);
}
