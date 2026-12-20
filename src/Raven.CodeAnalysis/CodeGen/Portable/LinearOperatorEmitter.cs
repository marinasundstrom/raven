using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearOperatorEmitter
{
    NamedTypeSymbol? GraphemeOwner { get; }
    bool OperatorValue(BoundExpression expression, bool boundary);
    bool NumericOperand(BoundExpression expression, TypeSymbol expected, bool boundary);
    bool LogicalBranch(BoundExpression expression, int target, bool jumpIfTrue, SyntaxNode syntax, bool boundary);
    bool RejectOperator(string detail, SyntaxNode syntax);
}
