using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ElementAssignmentServices
{
    BoundNodeFactory AssignmentValueServices.Factory => BoundFactory;

    LocalSymbol ReferenceAssignmentServices.ReferenceTemp(TypeSymbol type, SyntaxNode syntax) =>
        CreateTempLocal("reference", type, syntax);

    TypeSymbol ElementAssignmentServices.ErrorType => Compilation.ErrorTypeSymbol;

    BoundExpression? ElementAssignmentServices.InstanceAssignment(BoundArrayAccessExpression access,
        ExpressionSyntax right, ElementAccessExpressionSyntax syntax, SyntaxKind op) =>
        TryBindInstanceCompoundAssignment(access, right, syntax, op);

    BoundExpression AssignmentValueServices.Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary) =>
        BindCompoundRight(syntax, target, binary);

    BoundExpression AssignmentValueServices.Value(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax) =>
        binary == SyntaxKind.None
            ? ConvertValueForAssignment(right, target, syntax)
            : BindCompoundAssignmentValue(left, right, target, binary, syntax);

    BoundIndexerAccessExpression ElementAssignmentServices.Access(BoundExpression receiver, IndexerResolution resolution,
        PropertySymbol indexer, SyntaxNode syntax) => IndexerAccessBinding.Access(this, receiver, resolution, indexer, syntax);
}
