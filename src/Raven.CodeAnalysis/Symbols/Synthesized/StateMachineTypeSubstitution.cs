using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis.Symbols;

internal static class StateMachineTypeSubstitution
{
    internal static TypeSymbol Apply(TypeSymbol type, StateMachineServices services,
        ImmutableDictionary<TypeParameterSymbol, TypeParameterSymbol> map)
        => map.Count == 0 ? type : Rewrite(type, services, null, map);

    internal static TypeSymbol ApplySlots(TypeSymbol type, StateMachineServices services, NamedTypeSymbol owner)
        => Rewrite(type, services, owner, null);

    private static TypeSymbol Rewrite(TypeSymbol type, StateMachineServices services, NamedTypeSymbol? owner,
        ImmutableDictionary<TypeParameterSymbol, TypeParameterSymbol>? map)
    {
        if (type is TypeParameterSymbol parameter)
        {
            if (map is not null)
                return TryMapTypeParameter(map, parameter, out var replacement) ? replacement : parameter;

            if (owner is null || parameter.OwnerKind != TypeParameterOwnerKind.Method)
                return parameter;

            var index = parameter.Ordinal;
            if (owner is ConstructedNamedTypeSymbol constructed && (uint)index < (uint)constructed.TypeArguments.Length)
                return constructed.TypeArguments[index];

            var slots = owner.TypeParameters;
            return (uint)index < (uint)slots.Length ? slots[index] : parameter;
        }

        if (type is RefTypeSymbol reference)
        {
            var element = Rewrite(reference.ElementType, services, owner, map);
            return SymbolEqualityComparer.Default.Equals(element, reference.ElementType) ? type : new RefTypeSymbol(element);
        }

        if (type is AddressTypeSymbol address)
        {
            var element = Rewrite(address.ReferencedType, services, owner, map);
            return SymbolEqualityComparer.Default.Equals(element, address.ReferencedType) ? type : new AddressTypeSymbolImplementation(element);
        }

        if (type is ArrayTypeSymbol array)
        {
            var element = Rewrite(array.ElementType, services, owner, map);
            return SymbolEqualityComparer.Default.Equals(element, array.ElementType) ? type : ArrayTypeSymbolImplementation.WithElement(array, element);
        }

        if (type is PointerTypeSymbol pointer)
        {
            var element = Rewrite(pointer.PointedAtType, services, owner, map);
            return SymbolEqualityComparer.Default.Equals(element, pointer.PointedAtType) ? type : services.CreatePointerTypeSymbol(element);
        }

        if (type is not NamedTypeSymbol { IsGenericType: true, IsUnboundGenericType: false } named)
            return type;

        var arguments = named.TypeArguments;
        TypeSymbol[]? updated = null;
        for (var i = 0; i < arguments.Length; i++)
        {
            var original = arguments[i];
            var item = Rewrite(original, services, owner, map);
            if (SymbolEqualityComparer.Default.Equals(item, original))
                continue;

            updated ??= arguments.ToArray();
            updated[i] = item;
        }

        if (updated is null)
            return type;

        var definition = named.ConstructedFrom as NamedTypeSymbol ?? named;
        return definition.Construct(updated);
    }

    private static bool TryMapTypeParameter(
        ImmutableDictionary<TypeParameterSymbol, TypeParameterSymbol> map,
        TypeParameterSymbol typeParameter,
        out TypeParameterSymbol replacement)
    {
        static MethodSymbol? NormalizeMethodOwner(MethodSymbol? method)
            => method is null ? null : (MethodSymbol)(method.OriginalDefinition ?? method);

        static NamedTypeSymbol? NormalizeTypeOwner(NamedTypeSymbol? type)
            => type is null ? null : (NamedTypeSymbol)(type.OriginalDefinition ?? type);

        if (map.TryGetValue(typeParameter, out replacement!))
            return true;

        var normalized = (TypeParameterSymbol)(typeParameter.OriginalDefinition ?? typeParameter);
        if (!ReferenceEquals(normalized, typeParameter) && map.TryGetValue(normalized, out replacement!))
            return true;

        foreach (var entry in map)
        {
            var key = entry.Key;
            var normalizedKey = (TypeParameterSymbol)(key.OriginalDefinition ?? key);

            if (normalized.OwnerKind != normalizedKey.OwnerKind)
                continue;

            if (normalized.Ordinal != normalizedKey.Ordinal)
                continue;

            if (normalized.OwnerKind == TypeParameterOwnerKind.Method)
            {
                var normalizedMethodOwner = NormalizeMethodOwner(normalized.DeclaringMethodParameterOwner);
                var normalizedKeyMethodOwner = NormalizeMethodOwner(normalizedKey.DeclaringMethodParameterOwner);

                if (!SymbolEqualityComparer.Default.Equals(normalizedMethodOwner, normalizedKeyMethodOwner))
                {
                    continue;
                }
            }
            else
            {
                var normalizedTypeOwner = NormalizeTypeOwner(normalized.DeclaringTypeParameterOwner);
                var normalizedKeyTypeOwner = NormalizeTypeOwner(normalizedKey.DeclaringTypeParameterOwner);

                if (!SymbolEqualityComparer.Default.Equals(normalizedTypeOwner, normalizedKeyTypeOwner))
                {
                    continue;
                }
            }

            replacement = entry.Value;
            return true;
        }

        replacement = null!;
        return false;
    }
}
