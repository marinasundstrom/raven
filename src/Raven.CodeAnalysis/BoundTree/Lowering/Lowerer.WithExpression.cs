namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundExpression? VisitWithExpression(BoundWithExpression node) =>
        new WithExpressionLowering(this, this, GetCompilation().ErrorTypeSymbol).Lower(node);
}
