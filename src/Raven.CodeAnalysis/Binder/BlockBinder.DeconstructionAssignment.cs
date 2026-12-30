using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : DeconstructionAssignmentServices
{
    TypeSymbol DeconstructionAssignmentServices.ErrorType => Compilation.ErrorTypeSymbol;

    LocalSymbol DeconstructionAssignmentServices.CreateTemporary(string name, TypeSymbol type, ExpressionSyntax syntax)
        => CreateTempLocal(name, type, syntax);

    BoundExpression DeconstructionAssignmentServices.BindStore(ExpressionSyntax syntax, BoundExpression value)
        => BindAssignment(syntax, syntax, syntax, SyntaxKind.EqualsToken, value);
}
