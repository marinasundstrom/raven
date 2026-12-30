namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : ExpressionTreeLoweringServices
{
    private BoundExpression? LowerExpressionTree(BoundConversionExpression conversion, BoundFunctionExpression lambda)
    {
        if (conversion.Type is not { } target || !ExpressionTreeTypes.TryGetDelegateType(target, out var callback))
            return null;

        var expression = _context.ExpressionFactoryType;
        var parameter = _context.ExpressionParameterType;
        var systemType = _context.GetSpecialType(SpecialType.System_Type);
        if (expression is null || parameter is null || systemType.TypeKind == TypeKind.Error)
            return null;

        return new ExpressionTreeLowering(this, expression, parameter, systemType,
            _context.GetSpecialType(SpecialType.System_String), _context.UnitTypeSymbol)
            .Lower(lambda, callback, target);
    }

    LocalSymbol ExpressionTreeLoweringServices.ParameterLocal(string name, TypeSymbol type)
        => CreateTempLocal(name, type, isMutable: false);

    TypeSymbol ExpressionTreeLoweringServices.ArrayOf(TypeSymbol element)
        => _context.CreateArrayTypeSymbol(element, 1, null);

    Conversion ExpressionTreeLoweringServices.Classify(TypeSymbol source, TypeSymbol target)
        => _context.Operators.ClassifyConversion(source, target, includeUserDefined: true);
}
