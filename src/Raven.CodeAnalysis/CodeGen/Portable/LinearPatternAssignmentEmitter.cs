using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearPatternAssignmentEmitter
{
    bool PatternValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary, bool materializeUnit);

    Conversion PatternConversion(TypeSymbol input, TypeSymbol target);

    bool HoistedReceiver(NamedTypeSymbol owner, SyntaxNode syntax);

    bool RejectBinding(string detail, SyntaxNode syntax);
}
