namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitBinaryExpression(BoundBinaryExpression node)
        => NumericConstantLowering.Fold((BoundBinaryExpression)base.VisitBinaryExpression(node)!);
}
