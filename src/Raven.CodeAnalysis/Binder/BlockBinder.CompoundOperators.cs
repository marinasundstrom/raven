using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ObjectInitializerServices
{
    private BoundExpression BindCompoundRight(ExpressionSyntax syntax, TypeSymbol targetType, SyntaxKind binary) =>
        CompoundOperatorBinding.IsShift(binary) ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, targetType);

    private BoundExpression BindCompoundAssignmentValue(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax) =>
        CompoundOperatorBinding.Bind(this, _diagnostics, left, right, target, binary, syntax);

    TypeSymbol RightOperandServices.ErrorType => Compilation.ErrorTypeSymbol;

    bool CompoundOperatorServices.Checked(SyntaxNode? syntax) => IsCheckedContext(syntax);

    BoundExpression RightOperandServices.Prepare(BoundExpression right, TypeSymbol target, ExpressionSyntax syntax) =>
        ConvertAssignmentInput(right, target, target, syntax, bindLambda: false);

    BoundExpression CompoundOperatorServices.Binary(SyntaxKind kind, BoundExpression left, BoundExpression right,
        ExpressionSyntax syntax) => BinaryExpressionBinding.Resolve(this, kind, left, right, syntax.GetLocation(), null, null, syntax.Parent);

    Conversion CompoundOperatorServices.Classify(TypeSymbol source, TypeSymbol target) =>
        Compilation.ClassifyConversion(source, target);

    BoundExpression CompoundOperatorServices.ConvertResult(BoundExpression value, TypeSymbol target, ExpressionSyntax syntax) =>
        ConvertValueForAssignment(value, target, syntax);

    private BoundExpression? TryBindInstanceCompoundAssignment(BoundExpression left, ExpressionSyntax? rightSyntax,
        SyntaxNode leftSyntax, SyntaxKind operatorToken, bool returnInvocation = false) =>
        InstanceOperatorBinding.Bind(this, this, _diagnostics, left, rightSyntax, leftSyntax, operatorToken, returnInvocation);
}
