using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearBranchEmitter
{
    bool BranchValue(BoundExpression expression, bool atStatementBoundary);

    bool BranchPattern(BoundIsPatternExpression test, int fail, SyntaxNode syntax, bool atStatementBoundary);
}
