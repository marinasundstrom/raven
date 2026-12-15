using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : CompoundOperatorServices
{
    private BoundExpression BindCompoundRight(ExpressionSyntax syntax, TypeSymbol targetType, SyntaxKind binary) =>
        CompoundOperatorBinding.IsShift(binary) ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, targetType);

    private BoundExpression BindCompoundAssignmentValue(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax) =>
        CompoundOperatorBinding.Bind(this, _diagnostics, left, right, target, binary, syntax);

    TypeSymbol CompoundOperatorServices.ErrorType => Compilation.ErrorTypeSymbol;

    bool CompoundOperatorServices.Checked(SyntaxNode? syntax) => IsCheckedContext(syntax);

    BoundExpression CompoundOperatorServices.Prepare(BoundExpression right, TypeSymbol target, ExpressionSyntax syntax) =>
        PrepareRightForAssignment(right, target, syntax);

    BoundExpression CompoundOperatorServices.Binary(SyntaxKind kind, BoundExpression left, BoundExpression right,
        ExpressionSyntax syntax) => BindBinaryExpression(kind, left, right, syntax.GetLocation(), callSyntax: syntax.Parent);

    Conversion CompoundOperatorServices.Classify(TypeSymbol source, TypeSymbol target) =>
        Compilation.ClassifyConversion(source, target);

    BoundExpression CompoundOperatorServices.ConvertResult(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax) =>
        ConvertValueForAssignment(value, target, syntax);

    private BoundObjectInitializerAssignmentEntry? BindInitializerMember(TypeSymbol owner, Symbol member,
        TypeSymbol type, SyntaxToken token, ExpressionSyntax syntax)
    {
        var binary = CompoundOperatorBinding.BinaryKind(token.Kind);
        var right = binary is { } kind && CompoundOperatorBinding.IsShift(kind)
            ? BindExpression(syntax, allowReturn: false)
            : BindExpressionWithTargetType(syntax, type, allowReturn: false);
        if (right is BoundErrorExpression)
            return null;
        if (token.Kind == SyntaxKind.EqualsToken)
        {
            var value = PrepareRightForAssignment(right, type, syntax);
            return value is BoundErrorExpression ? null : new BoundObjectInitializerAssignmentEntry(member, value);
        }
        if (binary is null)
        {
            _diagnostics.ReportOperatorCannotBeAppliedToOperandsOfTypes(token.Text,
                type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                right.Type!.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
            return null;
        }

        // The instance is allocated by lowering. Only this marker is replaced.
        var receiver = new BoundTypeExpression(owner);
        var left = new BoundMemberAccessExpression(receiver, member);
        var result = BindCompoundAssignmentValue(left, right, type, binary.Value, syntax);
        if (result is BoundErrorExpression)
            return null;
        BoundExpression store = member is FieldSymbol field
            ? BoundFactory.CreateFieldAssignmentExpression(receiver, field, result)
            : BoundFactory.CreatePropertyAssignmentExpression(receiver, (PropertySymbol)member, result);
        if (binary == SyntaxKind.QuestionQuestionToken)
            store = GuardNullCoalescingAssignment(store, syntax);
        return new BoundObjectInitializerAssignmentEntry(member, token.Kind, right,
            new InitializerOperation(receiver, right, store));
    }
}
