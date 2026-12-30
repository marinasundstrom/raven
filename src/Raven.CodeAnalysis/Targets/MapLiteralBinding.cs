using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Targets;

internal sealed record MapLiteralBinding(MethodSymbol PairConstructor, MethodSymbol ListConstructor,
    MethodSymbol AddPair, MethodSymbol MapConstructor, PropertySymbol Comparer)
{
    internal static MapLiteralBinding? ResolveNeoClr(NamedTypeSymbol target, string? provider)
    {
        if (target.ContainingAssembly is not { } owner || owner.Name != provider ||
            target.TypeArguments is not [var key, var value] || key.SpecialType != SpecialType.System_String ||
            target.OriginalDefinition is not NamedTypeSymbol definition ||
            definition.ToFullyQualifiedMetadataName() is not ("System.Collections.Map`2" or "System.Collections.MutableMap`2"))
            return null;

        if (owner.GetTypeByMetadataName("System.Collections.KeyValuePair`2")?.Construct(key, value) is not NamedTypeSymbol pair ||
            Select(ImmutableArray<Symbol>.CastUp(pair.InstanceConstructors), key, value) is not { } pairCtor ||
            owner.GetTypeByMetadataName("System.Collections.ArrayList`1")?.Construct(pair) is not NamedTypeSymbol list ||
            Select(ImmutableArray<Symbol>.CastUp(list.InstanceConstructors)) is not { } listCtor ||
            Select(list.GetMembers("Add"), pair) is not { } add ||
            add.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
            return null;

        if (owner.GetTypeByMetadataName("System.Collections.Iterable`1")?.Construct(pair) is not NamedTypeSymbol items ||
            owner.GetTypeByMetadataName("System.Collections.EqualityComparer`1")?.Construct(key) is not NamedTypeSymbol comparer ||
            owner.GetTypeByMetadataName("System.Collections.HashMap`2")?.Construct(key, value) is not NamedTypeSymbol map ||
            Select(ImmutableArray<Symbol>.CastUp(map.InstanceConstructors), items, comparer) is not { } mapCtor ||
            owner.GetTypeByMetadataName("System.StringComparer") is not { } strings)
            return null;

        foreach (var member in strings.GetMembers("Ordinal"))
        {
            if (member is PropertySymbol { IsStatic: true, GetMethod.DeclaredAccessibility: Accessibility.Public } ordinal &&
                SymbolEqualityComparer.Default.Equals(ordinal.Type, strings))
                return new(pairCtor, listCtor, add, mapCtor, ordinal);
        }
        return null;
    }

    private static MethodSymbol? Select(ImmutableArray<Symbol> members, TypeSymbol? first = null, TypeSymbol? second = null)
    {
        var count = first is null ? 0 : second is null ? 1 : 2;
        MethodSymbol? selected = null;
        foreach (var member in members)
        {
            if (member is not MethodSymbol { IsStatic: false, IsGenericMethod: false, DeclaredAccessibility: Accessibility.Public } method)
                continue;
            var parameters = method.Parameters;
            if (parameters.Length != count ||
                first is not null && !Accepts(parameters[0], first) ||
                second is not null && !Accepts(parameters[1], second))
                continue;
            if (selected is not null)
                return null;
            selected = method;
        }
        return selected;
    }

    private static bool Accepts(ParameterSymbol parameter, TypeSymbol type) =>
        parameter.RefKind == RefKind.None && SymbolEqualityComparer.Default.Equals(parameter.Type, type);
}
