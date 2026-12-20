namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : ConversionLoweringServices
{
    public override BoundNode? VisitConversionExpression(BoundConversionExpression node)
        => UnionLowering.RewriteConversion(node, this, this);

    BoundExpression? ConversionLoweringServices.TryRewriteExpressionTree(BoundConversionExpression node, BoundFunctionExpression lambda)
        => LowerExpressionTree(node, lambda);

    Conversion ConversionLoweringServices.ClassifyArgument(TypeSymbol source, TypeSymbol destination)
        => _context.Operators.ClassifyConversion(source, destination, includeUserDefined: false);
}
