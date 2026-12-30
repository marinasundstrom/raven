using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal interface LinearArrayEmitter
{
    bool ArrayValue(BoundExpression expression, TypeSymbol? expected);

    bool ArrayIndexReceiver(BoundExpression index, SyntaxNode syntax);

    bool SpillArrayValue(BoundExpression expression, TypeSymbol type, out int slot);

    bool RejectArray(string detail, SyntaxNode syntax);
}
