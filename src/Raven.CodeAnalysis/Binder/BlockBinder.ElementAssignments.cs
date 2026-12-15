using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ElementAssignmentServices
{
    BoundNodeFactory ElementAssignmentServices.Factory => BoundFactory;

    TypeSymbol ElementAssignmentServices.ErrorType => Compilation.ErrorTypeSymbol;

    BoundExpression? ElementAssignmentServices.InstanceAssignment(BoundArrayAccessExpression access,
        ExpressionSyntax right, ElementAccessExpressionSyntax syntax, SyntaxKind op) =>
        TryBindInstanceCompoundAssignment(access, right, syntax, op);

    BoundExpression ElementAssignmentServices.Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary) =>
        BindCompoundRight(syntax, target, binary);

    BoundExpression ElementAssignmentServices.Value(BoundExpression left, BoundExpression right, TypeSymbol target,
        SyntaxKind binary, ExpressionSyntax syntax) =>
        binary == SyntaxKind.None
            ? ConvertValueForAssignment(right, target, syntax)
            : BindCompoundAssignmentValue(left, right, target, binary, syntax);

    BoundIndexerAccessExpression ElementAssignmentServices.Access(BoundExpression receiver, IndexerResolution resolution,
        PropertySymbol indexer, SyntaxNode syntax) => CreateIndexerAccess(receiver, resolution, indexer, syntax);
}
