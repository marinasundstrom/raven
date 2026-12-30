using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed class ScopedExtensionSearch : ExtensionSearch
{
    private readonly ExtensionCacheScope _scope;
    private readonly ExtensionAggregation _aggregation;
    private readonly BinderExtensionNameCache _byName;
    private readonly BinderExtensionCache<MethodSymbol> _methods;
    private readonly BinderExtensionCache<PropertySymbol> _properties;
    private readonly BinderExtensionCache<MethodSymbol> _staticMethods;
    private readonly BinderExtensionCache<PropertySymbol> _staticProperties;

    internal ScopedExtensionSearch(ExtensionCacheScope scope, ExtensionAggregation aggregation)
    {
        _scope = scope;
        _aggregation = aggregation;
        _byName = new(CollectByName);
        _methods = new(CollectMethods);
        _properties = new(CollectProperties);
        _staticMethods = new(CollectStaticMethods);
        _staticProperties = new(CollectStaticProperties);
    }

    internal static ScopedExtensionSearch? Resolve(Lazy<ScopedExtensionSearch> search, bool cachedOnly)
        => cachedOnly && !search.IsValueCreated ? null : search.Value;

    public IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name) => _byName.Lookup(_scope, name);

    private ImmutableArray<MethodSymbol> CollectByName(string name) => _aggregation.MethodsByName(name);

    public IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches)
        => _methods.Lookup(_scope, name, receiverType, includePartialMatches);

    public bool TryGetCachedExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<MethodSymbol> members)
        => _methods.TryGetCachedInScope(_scope, name, receiverType, includePartialMatches, out members);

    private ImmutableArray<MethodSymbol> CollectMethods(string? name, TypeSymbol receiver, bool partialMatch)
        => _aggregation.Methods(name, receiver, partialMatch, isStatic: false);

    public IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches)
        => _properties.Lookup(_scope, name, receiverType, includePartialMatches);

    public bool TryGetCachedExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<PropertySymbol> members)
        => _properties.TryGetCachedInScope(_scope, name, receiverType, includePartialMatches, out members);

    private ImmutableArray<PropertySymbol> CollectProperties(string? name, TypeSymbol receiver, bool partialMatch)
        => _aggregation.Properties(name, receiver, partialMatch, isStatic: false);

    public IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches)
        => _staticMethods.Lookup(_scope, name, receiverType, includePartialMatches);

    public bool TryGetCachedExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<MethodSymbol> members)
        => _staticMethods.TryGetCachedInScope(_scope, name, receiverType, includePartialMatches, out members);

    private ImmutableArray<MethodSymbol> CollectStaticMethods(string? name, TypeSymbol receiver, bool partialMatch)
        => _aggregation.Methods(name, receiver, partialMatch, isStatic: true);

    public IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches)
        => _staticProperties.Lookup(_scope, name, receiverType, includePartialMatches);

    public bool TryGetCachedExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
        out ImmutableArray<PropertySymbol> members)
        => _staticProperties.TryGetCachedInScope(_scope, name, receiverType, includePartialMatches, out members);

    private ImmutableArray<PropertySymbol> CollectStaticProperties(string? name, TypeSymbol receiver, bool partialMatch)
        => _aggregation.Properties(name, receiver, partialMatch, isStatic: true);
}
