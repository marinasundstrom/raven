namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer
{
    public override BoundNode? VisitIsPatternExpression(BoundIsPatternExpression node)
        => new PatternLowering(this, GetCompilation().NullTypeSymbol).RewriteIs(node);
}
