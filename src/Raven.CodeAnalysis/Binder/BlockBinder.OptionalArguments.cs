using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : OptionalArgumentServices
{
    protected BoundExpression CreateOptionalArgument(ParameterSymbol parameter, SyntaxNode? callSyntax)
    {
        var expression = CreateOptionalArgument(parameter);

        if (ReportStructUnionArgumentMayBeDefault(parameter, parameter.Type, expression, callSyntax))
            return new BoundErrorExpression(parameter.Type, null, BoundExpressionReason.ArgumentBindingFailed);

        return expression;
    }

    protected override BoundExpression CreateOptionalArgument(ParameterSymbol parameter) =>
        OptionalArgumentBinding.Create(this, parameter);

    NamedTypeSymbol OptionalArgumentServices.GetSpecialType(SpecialType type) => Compilation.GetSpecialType(type);

    BoundExpression OptionalArgumentServices.NullLiteral(TypeSymbol type) => BoundFactory.NullLiteral(type);

    BoundExpression? OptionalArgumentServices.BindNone(TypeSymbol type, Location location) =>
        TryBindDiscriminatedUnionCase(type, OptionalFacts.NoneCaseName, location);

    BoundExpression? OptionalArgumentServices.ConvertLiteral(BoundLiteralExpression literal, TypeSymbol type)
    {
        var conversion = Compilation.ClassifyConversion(literal.Type!, type);
        return conversion.Exists && conversion.IsImplicit ? ApplyConversion(literal, type, conversion) : null;
    }

    void OptionalArgumentServices.ReportInvalidDefault(ParameterSymbol parameter, TypeSymbol parameterType)
    {
        var parameterTypeDisplay = parameterType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var parameterName = parameter.Name ?? string.Empty;
        var location = parameter.Locations.FirstOrDefault() ?? Location.None;

        _diagnostics.ReportOptionalParameterDefaultValueCannotConvert(parameterName, parameterTypeDisplay, location);
    }
}
