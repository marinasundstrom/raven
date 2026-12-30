using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// Transparent binders forward to their parent. A scope with imports or declarations
// supplies its own search, even on a cold cache probe.
internal abstract class ExtensionBinder : ExtensionSearch
{
    protected abstract ExtensionSearch? GetExtensionSource(bool cachedOnly);

    public virtual IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name)
        => string.IsNullOrEmpty(name) ? [] : GetExtensionSource(cachedOnly: false)?.LookupExtensionMethodsByName(name) ?? [];

    public virtual IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => receiverType is null || receiverType.TypeKind == TypeKind.Error
            ? []
            : GetExtensionSource(cachedOnly: false)?.LookupExtensionMethods(name, receiverType, includePartialMatches) ?? [];

    public virtual bool TryGetCachedExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<MethodSymbol> methods)
    {
        if (receiverType is not null && receiverType.TypeKind != TypeKind.Error && GetExtensionSource(cachedOnly: true) is { } source)
            return source.TryGetCachedExtensionMethods(name, receiverType, includePartialMatches, out methods);

        methods = [];
        return false;
    }

    public virtual IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => receiverType is null || receiverType.TypeKind == TypeKind.Error
            ? []
            : GetExtensionSource(cachedOnly: false)?.LookupExtensionProperties(name, receiverType, includePartialMatches) ?? [];

    public virtual bool TryGetCachedExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<PropertySymbol> properties)
    {
        if (receiverType is not null && receiverType.TypeKind != TypeKind.Error && GetExtensionSource(cachedOnly: true) is { } source)
            return source.TryGetCachedExtensionProperties(name, receiverType, includePartialMatches, out properties);

        properties = [];
        return false;
    }

    public virtual IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => receiverType is null || receiverType.TypeKind == TypeKind.Error
            ? []
            : GetExtensionSource(cachedOnly: false)?.LookupExtensionStaticMethods(name, receiverType, includePartialMatches) ?? [];

    public virtual bool TryGetCachedExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<MethodSymbol> methods)
    {
        if (receiverType is not null && receiverType.TypeKind != TypeKind.Error && GetExtensionSource(cachedOnly: true) is { } source)
            return source.TryGetCachedExtensionStaticMethods(name, receiverType, includePartialMatches, out methods);

        methods = [];
        return false;
    }

    public virtual IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => receiverType is null || receiverType.TypeKind == TypeKind.Error
            ? []
            : GetExtensionSource(cachedOnly: false)?.LookupExtensionStaticProperties(name, receiverType, includePartialMatches) ?? [];

    public virtual bool TryGetCachedExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<PropertySymbol> properties)
    {
        if (receiverType is not null && receiverType.TypeKind != TypeKind.Error && GetExtensionSource(cachedOnly: true) is { } source)
            return source.TryGetCachedExtensionStaticProperties(name, receiverType, includePartialMatches, out properties);

        properties = [];
        return false;
    }
}
