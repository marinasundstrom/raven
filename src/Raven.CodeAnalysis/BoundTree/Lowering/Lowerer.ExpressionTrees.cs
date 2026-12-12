using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : ExpressionTreeLoweringServices
{
    private BoundExpression? LowerExpressionTree(BoundConversionExpression conversion, BoundFunctionExpression lambda)
    {
        if (conversion.Type is not { } target)
            return null;

        if (!ExpressionTreeTypes.TryGetDelegateType(target, out var callback))
        {
            callback = lambda.DelegateType as NamedTypeSymbol;
            if (callback?.GetDelegateInvokeMethod() is null)
                return null;
        }

        var compilation = GetCompilation();
        var expression = compilation.GetTypeByMetadataName("System.Linq.Expressions.Expression");
        var parameter = compilation.GetTypeByMetadataName("System.Linq.Expressions.ParameterExpression");
        var systemType = compilation.GetSpecialType(SpecialType.System_Type);
        if (expression is null || parameter is null || systemType.TypeKind == TypeKind.Error)
            return null;

        return new ExpressionTreeLowering(this, expression, parameter, systemType,
            compilation.GetSpecialType(SpecialType.System_String), compilation.UnitTypeSymbol)
            .Lower(lambda, callback, target);
    }

    LocalSymbol ExpressionTreeLoweringServices.ParameterLocal(string name, TypeSymbol type)
        => CreateTempLocal(name, type, isMutable: false);

    TypeSymbol ExpressionTreeLoweringServices.ArrayOf(TypeSymbol element)
        => GetCompilation().CreateArrayTypeSymbol(element, 1);

    Conversion ExpressionTreeLoweringServices.Classify(TypeSymbol source, TypeSymbol target)
        => GetCompilation().ClassifyConversion(source, target);
}
