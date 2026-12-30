using System.Diagnostics.CodeAnalysis;
using System.Linq;

namespace Raven.CodeAnalysis.Symbols;

internal static partial class UnionSymbolExtensions
{
    internal static bool TryFindUnionCaseType(
        this NamedTypeSymbol targetType,
        string caseName,
        [NotNullWhen(true)] out NamedTypeSymbol? caseType)
    {
        caseType = null;

        var normalizedType = targetType.UnwrapLiteralType() ?? targetType;
        normalizedType = normalizedType.GetNonNullableType();
        if (normalizedType is not NamedTypeSymbol namedType)
            return false;

        var unionSymbol = namedType.TryGetUnion()
            ?? namedType.TryGetUnionCase()?.Union;
        if (unionSymbol is null)
            return false;

        var unionCarrier = namedType.TryGetUnion() is not null
            ? namedType
            : unionSymbol as NamedTypeSymbol;
        if (unionCarrier is null)
            return false;

        if (!TryFindUnionCaseDefinition(unionSymbol, caseName, out var caseDefinition) ||
            caseDefinition is not NamedTypeSymbol namedCaseDefinition)
        {
            return false;
        }

        caseType = ProjectCaseTypeToUnionArguments(namedCaseDefinition, unionCarrier);
        return true;
    }

    private static bool TryFindUnionCaseDefinition(
        UnionSymbol unionSymbol,
        string caseName,
        [NotNullWhen(true)] out UnionCaseTypeSymbol? caseType)
    {
        caseType = unionSymbol.DeclaredCaseTypes.FirstOrDefault(@case =>
            string.Equals(@case.Name, caseName, System.StringComparison.Ordinal));
        if (caseType is not null)
            return true;

        if (TypeSubstitution.GetDefinitionForSubstitution(unionSymbol) is UnionSymbol definition &&
            !ReferenceEquals(definition, unionSymbol))
        {
            caseType = definition.DeclaredCaseTypes.FirstOrDefault(@case =>
                string.Equals(@case.Name, caseName, System.StringComparison.Ordinal));
            if (caseType is not null)
                return true;
        }

        caseType = unionSymbol.Variants
            .OfType<UnionCaseTypeSymbol>()
            .FirstOrDefault(@case => string.Equals(@case.Name, caseName, System.StringComparison.Ordinal));
        return caseType is not null;
    }

    private static NamedTypeSymbol ProjectCaseTypeToUnionArguments(
        NamedTypeSymbol caseType,
        NamedTypeSymbol unionType)
    {
        if (!caseType.IsGenericType || caseType.TypeParameters.IsDefaultOrEmpty)
            return caseType;

        var unionDefinition = unionType.TryGetUnion() ?? unionType;
        var unionTypeParameters = unionDefinition.TypeParameters;
        var unionTypeArguments = unionType.TypeArguments;

        if (unionTypeParameters.IsDefaultOrEmpty || unionTypeArguments.IsDefaultOrEmpty)
            return caseType;

        var caseSymbol = caseType.TryGetUnionCase();
        if (caseSymbol is null)
            return caseType;

        var projectedArguments = new TypeSymbol[caseType.TypeParameters.Length];
        var changed = false;
        for (var i = 0; i < caseType.TypeParameters.Length; i++)
        {
            var parameter = caseType.TypeParameters[i];
            if (Raven.CodeAnalysis.UnionFacts.TryProjectCaseTypeParameterFromUnionArguments(
                    caseSymbol,
                    parameter,
                    unionTypeParameters,
                    unionTypeArguments,
                    out var mapped))
            {
                projectedArguments[i] = mapped;
                if (!AreEquivalentGenericInstantiationArgument(mapped, parameter))
                    changed = true;
            }
            else
            {
                projectedArguments[i] = parameter;
            }
        }

        return changed && caseType.Construct(projectedArguments) is NamedTypeSymbol projectedCase
            ? projectedCase
            : caseType;
    }

    private static bool AreEquivalentGenericInstantiationArgument(TypeSymbol candidate, TypeSymbol parameter)
    {
        if (SymbolEqualityComparer.Default.Equals(candidate, parameter))
            return true;

        if (candidate is TypeParameterSymbol candidateParameter &&
            parameter is TypeParameterSymbol expectedParameter)
        {
            return string.Equals(candidateParameter.Name, expectedParameter.Name, System.StringComparison.Ordinal);
        }

        return false;
    }

    // An unprojected signature may stand for a constructed member. Two closed
    // alternatives such as List<int> and List<string> must remain distinct.
    internal static bool MatchesOpenUnionMember(TypeSymbol left, TypeSymbol right)
    {
        if (left is not NamedTypeSymbol a || right is not NamedTypeSymbol b ||
            a.OriginalDefinition is not { } aDefinition || b.OriginalDefinition is not { } bDefinition)
            return false;

        return (ReferenceEquals(a, aDefinition) || ReferenceEquals(b, bDefinition) ||
            HasTypeParameter(a) || HasTypeParameter(b)) && aDefinition.MetadataIdentityEquals(bDefinition);
    }

    private static bool HasTypeParameter(NamedTypeSymbol type)
    {
        foreach (var argument in type.TypeArguments)
        {
            if (argument is TypeParameterSymbol)
                return true;
        }

        return false;
    }

    public static bool TryGetUnionCarrierConstructor(
        this NamedTypeSymbol unionType,
        TypeSymbol caseType,
        [NotNullWhen(true)] out MethodSymbol? constructor)
    {
        MethodSymbol? selected = null;
        foreach (var candidate in unionType.Constructors)
        {
            if (candidate.IsStatic)
                continue;
            var parameters = candidate.Parameters;
            if (parameters.Length != 1)
                continue;

            var input = parameters[0].Type;
            if (input.MetadataIdentityEquals(caseType))
            {
                selected = candidate;
                break;
            }
            if (selected is null && MatchesOpenUnionMember(input, caseType))
                selected = candidate;
        }

        if (selected is null)
        {
            constructor = null;
            return false;
        }

        if (unionType is ConstructedNamedTypeSymbol constructedUnion)
        {
            var definition = selected switch
            {
                SubstitutedMethodSymbol substituted => substituted.OriginalDefinition ?? selected,
                ConstructedMethodSymbol constructed => constructed.Definition,
                _ => selected,
            };
            constructor = new SubstitutedMethodSymbol(definition, constructedUnion);
        }
        else
        {
            constructor = selected;
        }
        return true;
    }
}
