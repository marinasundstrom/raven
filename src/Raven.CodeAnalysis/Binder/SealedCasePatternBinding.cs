using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class SealedCasePatternBinding
{
    internal static BoundPattern? TryBind(PositionalPatternServices services, DiagnosticBag diagnostics,
        string name, TypeSymbol? qualifier, TypeSymbol? input, Location nameLocation, Location argumentsLocation,
        VariableDesignationSyntax? designation, ImmutableArray<PatternSyntax> arguments,
        NominalDeconstructionPatternSyntax? nominal)
    {
        var lookup = (qualifier ?? input)?.GetNonNullableType();
        if (lookup is null)
            return null;

        if (!SealedHierarchyFacts.TryGetCaseDefinition(lookup, name, out var root, out var definition) &&
            (qualifier is null || !SealedHierarchyFacts.TryGetCaseDefinition(input, name, out root, out definition)))
            return null;

        if (definition is null)
        {
            // A nominal head may still name an ordinary type.
            if (nominal is not null)
                return null;

            diagnostics.ReportCasePatternCaseNotFound(
                root.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), name, nameLocation);
            return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.NotFound);
        }

        var hierarchy = input as NamedTypeSymbol ?? lookup as NamedTypeSymbol ?? root;
        var projected = SealedHierarchyFacts.ProjectCaseTypeToHierarchyArguments(definition, hierarchy);
        var target = services.AccessibleType(projected, nameLocation);
        var effectiveInput = input ?? lookup;
        var count = nominal?.ArgumentList.Arguments.Count ?? arguments.Length;
        var reason = BoundExpressionReason.None;
        if (count > 0)
        {
            if (services.FindMethod(target, count) is { } method)
            {
                if (nominal is not null)
                    return DeconstructPatternBinding.Bind(services, diagnostics, nominal.ArgumentList.Arguments,
                        method, effectiveInput, target, designation, null);

                return PositionalPatternBinding.BindArguments(services, arguments, method, effectiveInput, target, designation);
            }

            diagnostics.ReportNominalDeconstructionPatternRequiresDeconstructableType(
                target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), argumentsLocation);
            reason = BoundExpressionReason.NotFound;
        }

        var designator = services.BindDesignation(designation, target);
        return new BoundPropertyPattern(effectiveInput, target, target, designator, ImmutableArray<BoundPropertySubpattern>.Empty, reason);
    }
}
