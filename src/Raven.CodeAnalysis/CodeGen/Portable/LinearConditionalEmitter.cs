using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearConditionalEmitter
{
    bool ConditionalValue(BoundExpression expression, TypeSymbol? expected, bool boundary);

    bool ConditionalStatement(BoundStatement statement, bool boundary);

    bool ConditionalBranch(BoundExpression condition, int target, SyntaxNode syntax, bool boundary);

    bool RejectConditional(string detail, BoundNode node);
}
