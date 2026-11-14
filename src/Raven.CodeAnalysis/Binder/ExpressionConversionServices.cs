namespace Raven.CodeAnalysis;

internal interface ExpressionConversionServices
{
    Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined);

    TypeSymbol NormalizeDestination(TypeSymbol destination);

    bool IsChecked(BoundExpression expression);

    Conversion ClassifyConstantConversion(TypeSymbol source, object? value, TypeSymbol destination);
}
