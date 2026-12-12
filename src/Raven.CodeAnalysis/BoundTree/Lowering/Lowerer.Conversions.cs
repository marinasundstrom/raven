namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : ConversionLoweringServices
{
    public override BoundNode? VisitConversionExpression(BoundConversionExpression node)
        => UnionLowering.RewriteConversion(node, this, this);

    BoundExpression? ConversionLoweringServices.TryRewriteExpressionTree(BoundConversionExpression node, BoundFunctionExpression lambda)
        => TryLowerExpressionTreeConversion(node, lambda, out var tree) ? tree : null;

    Conversion ConversionLoweringServices.ClassifyArgument(TypeSymbol source, TypeSymbol destination)
        => GetCompilation().ClassifyConversion(source, destination, includeUserDefined: false);
}
