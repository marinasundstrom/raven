namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitDictionaryExpression(BoundDictionaryExpression node) =>
        new DictionaryLowering(this).Lower(node, visitSymbols: true);
}
