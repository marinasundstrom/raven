using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ParamsArgumentServices : CollectionElementServices
{
    BoundExpression? ConvertWhole(TypeSymbol type, BoundExpression value, SyntaxNode? syntax);
    bool ShouldConvert(BoundExpression value);
    bool CanSpread(TypeSymbol source, TypeSymbol target);
    bool CanConvert(TypeSymbol target, BoundExpression value, out Conversion conversion);
    bool MayBeDefault(ParameterSymbol parameter, TypeSymbol type, BoundExpression value, SyntaxNode? syntax);
    BoundExpression Apply(BoundExpression value, TypeSymbol type, Conversion conversion, SyntaxNode? syntax);
    void ReportMismatch(TypeSymbol source, TypeSymbol target, Location location);
}

internal static class ParamsArgumentBinding
{
    internal static TypeSymbol? ElementType(TypeSymbol type) => type.GetNonNullableType() switch
    {
        ArrayTypeSymbol { IsSZArray: true } array => array.ElementType,
        NamedTypeSymbol named => CollectionElementInference.EnumerableElement(named),
        _ => null
    };

    internal static SyntaxNode? ArgumentSyntaxNode(BoundArgument argument) =>
        argument.Syntax is ArgumentSyntax syntax ? syntax.Expression : argument.Syntax;

    internal static BoundExpression Bind(ParamsArgumentServices host, DiagnosticBag diagnostics,
        ParameterSymbol parameter, BoundArgument[] arguments)
    {
        var type = parameter.Type;
        // A single unspread argument can supply the entire collection without copying.
        if (arguments is [{ IsSpread: false, Type: not null } single] &&
            host.ConvertWhole(type, single.Expression, ArgumentSyntaxNode(single)) is { } whole)
            return whole;

        if (ElementType(type) is not { } item)
            return new BoundErrorExpression(type, null, BoundExpressionReason.ArgumentBindingFailed);

        var elements = arguments.Length == 0 ? Array.Empty<BoundExpression>() : new BoundExpression[arguments.Length];
        for (var i = 0; i < arguments.Length; i++)
        {
            var argument = arguments[i];
            var syntax = ArgumentSyntaxNode(argument);
            elements[i] = argument.IsSpread
                ? Spread(host, diagnostics, item, argument.Expression, syntax)
                : Element(host, parameter, item, argument.Expression, syntax);
        }

        return new BoundCollectionExpression(type, elements, parameter);
    }

    private static BoundExpression Spread(ParamsArgumentServices host, DiagnosticBag diagnostics,
        TypeSymbol item, BoundExpression value, SyntaxNode? syntax)
    {
        if (value.Type is not { } source ||
            CollectionElementInference.Spread(host, source) is not { IsEnumerable: true, Element: var element })
        {
            var name = value.Type?.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? "unknown";
            diagnostics.ReportSpreadSourceMustBeEnumerable(name, syntax?.GetLocation() ?? Location.None);
            return new BoundErrorExpression(item, null, BoundExpressionReason.TypeMismatch);
        }

        if (host.CanSpread(element, item))
            return new BoundSpreadElement(value);

        host.ReportMismatch(element, item, syntax?.GetLocation() ?? Location.None);
        return new BoundErrorExpression(item, null, BoundExpressionReason.TypeMismatch);
    }

    private static BoundExpression Element(ParamsArgumentServices host, ParameterSymbol parameter,
        TypeSymbol item, BoundExpression value, SyntaxNode? syntax)
    {
        if (!host.ShouldConvert(value) || item.TypeKind == TypeKind.Error || value.Type is not { } source)
            return value;

        if (!host.CanConvert(item, value, out var conversion))
        {
            var location = syntax?.GetLocation() ?? parameter.Locations.FirstOrDefault();
            if (location is not null)
                host.ReportMismatch(source, item, location);
            return new BoundErrorExpression(item, null, BoundExpressionReason.TypeMismatch);
        }

        if (host.MayBeDefault(parameter, item, value, syntax))
            return new BoundErrorExpression(item, null, BoundExpressionReason.ArgumentBindingFailed);

        return host.Apply(value, item, conversion, syntax);
    }
}
