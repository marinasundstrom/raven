using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal partial struct LinearBodyLowering : LinearArrayEmitter
{
    bool LinearArrayEmitter.ArrayValue(BoundExpression expression, TypeSymbol? expected) => LowerValue(expression, expected);

    bool LinearArrayEmitter.ArrayIndexReceiver(BoundExpression index, SyntaxNode syntax) => TemporaryReceiver(index, syntax);

    bool LinearArrayEmitter.SpillArrayValue(BoundExpression expression, TypeSymbol type, out int slot) =>
        SpillOperand(expression, type, out slot);

    bool LinearArrayEmitter.RejectArray(string detail, SyntaxNode syntax) => Reject(detail, syntax);
}
