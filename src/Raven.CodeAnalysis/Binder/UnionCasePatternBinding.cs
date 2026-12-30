using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UnionCasePatternServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol UnitType { get; }
    BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected);
    BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type);
}

internal static class UnionCasePatternBinding
{
    internal static BoundPattern? TryBind(UnionCasePatternServices services, DiagnosticBag diagnostics,
        string name, TypeSymbol? qualifier, TypeSymbol? input, ImmutableArray<PatternSyntax> arguments,
        VariableDesignationSyntax? designation, Location nameLocation, Location argumentsLocation, bool bareIdentifier,
        NominalDeconstructionPatternSyntax? nominal = null)
    {
        var lookup = (qualifier ?? input)?.GetNonNullableType();
        if (lookup is null)
            return null;

        var union = lookup.TryGetUnion() ?? lookup.TryGetUnionCase()?.Union;
        if (union is null)
            return null;

        var cases = union.DeclaredCaseTypes;
        if (cases.IsDefaultOrEmpty)
            return null;

        foreach (var candidate in cases)
        {
            if (!string.Equals(candidate.Name, name, StringComparison.Ordinal))
                continue;

            var variant = Project(candidate, union) as UnionCaseTypeSymbol ?? candidate;
            var accessor = UnionPatternAccessors.ForBinding(lookup, union, variant);
            if (accessor is null)
                return bareIdentifier ? null : new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.NotFound);

            var bound = BindArguments(services, diagnostics, variant, arguments, argumentsLocation, nominal);
            var designator = bareIdentifier ? null : services.BindDesignation(designation, variant);
            return new BoundCasePattern(variant, accessor, bound, designator);
        }

        // Bare identifiers may still denote constants or types.
        if (bareIdentifier)
            return null;

        diagnostics.ReportCasePatternCaseNotFound(
            union.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), name, nameLocation);
        return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.NotFound);
    }

    private static ImmutableArray<BoundPattern> BindArguments(UnionCasePatternServices services, DiagnosticBag diagnostics,
        UnionCaseTypeSymbol variant, ImmutableArray<PatternSyntax> arguments, Location location,
        NominalDeconstructionPatternSyntax? nominal)
    {
        var parameters = variant.ConstructorParameters;
        var elements = nominal?.ArgumentList.Arguments ?? default;
        var count = nominal is null ? arguments.Length : elements.Count;
        if (count == 0)
        {
            if (parameters.IsEmpty)
                return ImmutableArray<BoundPattern>.Empty;

            if (parameters.Length == 1)
            {
                var unit = services.UnitType;
                var payload = parameters[0].Type;
                if (payload.SpecialType == SpecialType.System_Unit || SymbolEqualityComparer.Default.Equals(payload, unit))
                    return ImmutableArray.Create<BoundPattern>(new BoundConstantPattern(new BoundUnitExpression(unit)));
            }
        }

        if (count != parameters.Length)
            diagnostics.ReportCasePatternArgumentCountMismatch(variant.Name, parameters.Length, count, location);

        var bound = ImmutableArray.CreateBuilder<BoundPattern>(Math.Max(parameters.Length, count));
        for (var i = 0; i < count; i++)
        {
            var argument = nominal is null ? arguments[i] : elements[i].Pattern;
            bound.Add(services.BindArgument(argument, i < parameters.Length ? parameters[i].Type : null));
        }
        for (var i = count; i < parameters.Length; i++)
            bound.Add(new BoundDiscardPattern(parameters[i].Type, BoundExpressionReason.TypeMismatch));
        return bound.MoveToImmutable();
    }

    internal static NamedTypeSymbol Project(NamedTypeSymbol variant, NamedTypeSymbol union)
    {
        if (!variant.IsGenericType)
            return variant;

        var parameters = variant.TypeParameters;
        var unionParameters = union.TypeParameters;
        var arguments = union.TypeArguments;
        if (parameters.IsDefaultOrEmpty || unionParameters.IsDefaultOrEmpty || arguments.IsDefaultOrEmpty)
            return variant;

        var definition = variant.OriginalDefinition as UnionCaseTypeSymbol ?? variant as UnionCaseTypeSymbol;
        TypeSymbol[]? projected = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            TypeSymbol mapped = parameter;
            if (definition is null || !UnionFacts.TryProjectCaseTypeParameterFromUnionArguments(
                definition, parameter, unionParameters, arguments, out mapped))
            {
                for (var j = 0; j < unionParameters.Length && j < arguments.Length; j++)
                {
                    if (string.Equals(unionParameters[j].Name, parameter.Name, StringComparison.Ordinal))
                    {
                        mapped = arguments[j];
                        break;
                    }
                }
            }

            if (projected is null)
            {
                if (SymbolEqualityComparer.Default.Equals(mapped, parameter))
                    continue;

                projected = new TypeSymbol[parameters.Length];
                for (var j = 0; j < i; j++)
                    projected[j] = parameters[j];
            }
            projected[i] = mapped;
        }

        return projected is null ? variant : (NamedTypeSymbol)variant.Construct(projected);
    }
}
