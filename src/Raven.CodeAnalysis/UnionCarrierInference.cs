using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class UnionCarrierInference
{
    internal static NamedTypeSymbol? Project(NamedTypeSymbol caseType, UnionCaseTypeSymbol variant)
    {
        var arguments = caseType.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return null;

        var definition = variant.OriginalDefinition as UnionCaseTypeSymbol ?? variant;
        var parameters = definition.TypeParameters;
        if (parameters.IsDefaultOrEmpty || parameters.Length != arguments.Length)
            return null;

        var carrier = definition.Union;
        var unionDefinition = carrier.OriginalDefinition as NamedTypeSymbol ?? carrier;
        var slots = unionDefinition.TypeParameters;
        if (slots.IsDefaultOrEmpty)
            return null;

        TypeSymbol[]? projected = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            TypeParameterSymbol? mapped = null;
            if (definition is UnionCaseTypeParameterMapping mapping &&
                mapping.TryGetProjectedUnionTypeParameter(parameter, out var resolved))
                mapped = resolved;

            for (var j = 0; j < slots.Length; j++)
            {
                if (mapped is null ? slots[j].Name != parameter.Name : !SymbolEqualityComparer.Default.Equals(slots[j], mapped))
                    continue;

                if (projected is null)
                {
                    projected = new TypeSymbol[slots.Length];
                    for (var k = 0; k < slots.Length; k++)
                        projected[k] = slots[k];
                }
                projected[j] = arguments[i];
                break;
            }
        }

        return projected is null ? null : (NamedTypeSymbol)unionDefinition.Construct(projected);
    }

    internal static NamedTypeSymbol? Merge(NamedTypeSymbol left, NamedTypeSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return left;

        var definition = left.OriginalDefinition as NamedTypeSymbol ?? left;
        if (!SymbolEqualityComparer.Default.Equals(definition, right.OriginalDefinition as NamedTypeSymbol ?? right))
            return null;

        var first = left.TypeArguments;
        var second = right.TypeArguments;
        if (first.IsDefaultOrEmpty || second.IsDefaultOrEmpty)
            return first.IsDefaultOrEmpty && second.IsDefaultOrEmpty ? left : null;
        if (first.Length != second.Length)
            return null;

        TypeSymbol[]? merged = null;
        for (var i = 0; i < first.Length; i++)
        {
            if (SymbolEqualityComparer.Default.Equals(first[i], second[i]))
                continue;
            if (first[i] is TypeParameterSymbol && second[i] is not TypeParameterSymbol)
            {
                merged ??= first.ToArray();
                merged[i] = second[i];
            }
            else if (second[i] is not TypeParameterSymbol || first[i] is TypeParameterSymbol)
            {
                return null;
            }
        }

        return merged is null ? left : (NamedTypeSymbol)definition.Construct(merged);
    }
}
