using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearLocalEmitter
{
    SyntaxNode LocalSyntax(BoundNode node);

    bool LocalInitializer(BoundExpression expression, TypeSymbol expected, bool atStatementBoundary);

    bool RejectLocal(string detail, SyntaxNode syntax);
}
