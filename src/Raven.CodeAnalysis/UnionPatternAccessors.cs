using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal struct UnionPatternAccessors(
    NamedTypeSymbol carrier, TypeSymbol target, UnionCaseTypeSymbol? targetCase, bool allowOpenDefinition)
{
    private List<NamedTypeSymbol>? _visited;

    internal static MethodSymbol? ForBinding(TypeSymbol? input, UnionSymbol union, TypeSymbol member)
        => Find(input, union, member, allowOpenDefinition: true);

    internal static MethodSymbol? ForLowering(TypeSymbol? input, UnionSymbol union, TypeSymbol member)
    {
        // Provider patterns select their interface accessors during emission.
        if (input is NamedTypeSymbol named && UnionFacts.GetMemberProvider(named) is not null)
            return null;

        return Find(input, union, member, allowOpenDefinition: false);
    }

    private static MethodSymbol? Find(TypeSymbol? input, UnionSymbol union, TypeSymbol member, bool allowOpenDefinition)
    {
        var carrier = Unwrap(union);
        var search = new UnionPatternAccessors(carrier, member.GetNonNullableType(), member.TryGetUnionCase(), allowOpenDefinition);
        // The usual hit needs no candidate list or traversal of constructed definitions.
        return search.OnType(carrier)
            ?? search.SearchChain(carrier.ConstructedFrom as NamedTypeSymbol)
            ?? search.SearchChain(member as NamedTypeSymbol)
            ?? search.SearchChain(input as NamedTypeSymbol);
    }

    private MethodSymbol? SearchChain(NamedTypeSymbol? candidate)
    {
        while (candidate is not null)
        {
            var owner = Unwrap(candidate);
            if (SymbolEqualityComparer.Default.Equals(owner, carrier))
                return null;

            var visited = _visited ??= [];
            foreach (var previous in visited)
            {
                if (SymbolEqualityComparer.Default.Equals(owner, previous))
                    return null;
            }

            if (OnType(owner) is { } method)
                return method;

            visited.Add(owner);
            candidate = owner.ConstructedFrom as NamedTypeSymbol;
        }

        return null;
    }

    private readonly MethodSymbol? OnType(NamedTypeSymbol owner)
    {
        MethodSymbol? fallback = null;
        foreach (var symbol in owner.GetMembers("TryGetValue"))
        {
            if (symbol is not MethodSymbol method || method.IsStatic ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            var parameters = method.Parameters;
            if (parameters.IsDefaultOrEmpty || parameters.Length != 1)
                continue;

            var parameter = parameters[0];
            if (parameter.RefKind is not (RefKind.Out or RefKind.Ref))
                continue;

            var output = parameter.GetByRefElementType().GetNonNullableType();
            if (output.MetadataIdentityEquals(target))
                return method;

            if (fallback is null && CanProject(output))
                fallback = method;
        }

        return fallback;
    }

    private readonly bool CanProject(TypeSymbol output)
    {
        if (targetCase is not null && output.TryGetUnionCase() is { } variant &&
            variant.Ordinal == targetCase.Ordinal && UnionPatternTargets.SameCarrier(Unwrap(variant.Union), carrier))
            return true;

        return allowOpenDefinition && UnionSymbolExtensions.MatchesOpenUnionMember(output, target);
    }

    private static NamedTypeSymbol Unwrap(NamedTypeSymbol type)
    {
        while (type.IsAlias && type.UnderlyingSymbol is NamedTypeSymbol underlying)
            type = underlying;

        return type;
    }
}
