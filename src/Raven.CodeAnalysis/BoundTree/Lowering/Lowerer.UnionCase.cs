namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitUnionCaseExpression(BoundUnionCaseExpression node)
        => UnionLowering.CreateCase(node, this);
}
