using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ParamsArgumentServices
{
    BoundExpression? ParamsArgumentServices.ConvertWhole(TypeSymbol type, BoundExpression value, SyntaxNode? syntax) =>
        TryClassifyParameterArgument(type, value, out var target, out var conversion)
            ? ApplyConversion(value, target, conversion, syntax)
            : null;

    bool ParamsArgumentServices.ShouldConvert(BoundExpression value) => ShouldAttemptConversion(value);

    bool ParamsArgumentServices.CanSpread(TypeSymbol source, TypeSymbol target) =>
        IsAssignable(target, source, out _);

    bool ParamsArgumentServices.CanConvert(TypeSymbol target, BoundExpression value, out Conversion conversion) =>
        IsAssignable(target, value, out conversion);

    bool ParamsArgumentServices.MayBeDefault(ParameterSymbol parameter, TypeSymbol type, BoundExpression value, SyntaxNode? syntax) =>
        ReportStructUnionArgumentMayBeDefault(parameter, type, value, syntax);

    BoundExpression ParamsArgumentServices.Apply(BoundExpression value, TypeSymbol type, Conversion conversion, SyntaxNode? syntax) =>
        ApplyConversion(value, type, conversion, syntax);

    void ParamsArgumentServices.ReportMismatch(TypeSymbol source, TypeSymbol target, Location location) =>
        ReportCannotConvertFromTypeToType(source.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), location);
}
