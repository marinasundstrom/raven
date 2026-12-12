using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExtensionCacheScope
{
    bool CanCacheExtensionLookupResults { get; }
}

internal readonly record struct BinderExtensionLookupKey(string? Name, string ReceiverIdentity, bool IncludePartialMatches);

internal sealed class BinderExtensionCache<TMember>(Func<string?, TypeSymbol, bool, ImmutableArray<TMember>> lookup)
{
    private readonly Lazy<ConcurrentDictionary<BinderExtensionLookupKey, Lazy<ImmutableArray<TMember>>>> _entries = new();

    public IEnumerable<TMember> Lookup(ExtensionCacheScope scope, string? name, TypeSymbol? receiver, bool includePartialMatches)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error)
            yield break;

        var members = scope.CanCacheExtensionLookupResults
            ? GetOrAdd(name, receiver, includePartialMatches)
            : lookup(name, receiver, includePartialMatches);

        foreach (var member in members)
            yield return member;
    }

    // A parent result cannot account for members introduced by this scope.
    public bool TryGetCachedInScope(ExtensionCacheScope scope, string? name, TypeSymbol? receiver,
        bool includePartialMatches, out ImmutableArray<TMember> members)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error || !scope.CanCacheExtensionLookupResults)
        {
            members = ImmutableArray<TMember>.Empty;
            return false;
        }

        return TryGetCached(name, receiver, includePartialMatches, out members);
    }

    public ImmutableArray<TMember> GetOrAdd(string? name, TypeSymbol receiver, bool includePartialMatches)
    {
        var entries = _entries.Value;
        var key = new BinderExtensionLookupKey(name, receiver.GetLookupIdentityKey(), includePartialMatches);
        if (entries.TryGetValue(key, out var existing))
            return existing.Value;

        return entries.GetOrAdd(key, CreateEntry(name, receiver, includePartialMatches)).Value;
    }

    private Lazy<ImmutableArray<TMember>> CreateEntry(string? name, TypeSymbol receiver, bool includePartialMatches)
        => new(() => lookup(name, receiver, includePartialMatches));

    public bool TryGetCached(string? name, TypeSymbol receiver, bool includePartialMatches, out ImmutableArray<TMember> members)
    {
        if (_entries.IsValueCreated &&
            _entries.Value.TryGetValue(new BinderExtensionLookupKey(name, receiver.GetLookupIdentityKey(), includePartialMatches), out var entry) &&
            entry.IsValueCreated)
        {
            members = entry.Value;
            return true;
        }

        members = ImmutableArray<TMember>.Empty;
        return false;
    }
}

internal sealed class BinderExtensionNameCache(Func<string, ImmutableArray<MethodSymbol>> lookup)
{
    private readonly Lazy<ConcurrentDictionary<string, Lazy<ImmutableArray<MethodSymbol>>>> _entries = new();

    public IEnumerable<MethodSymbol> Lookup(ExtensionCacheScope scope, string? name)
    {
        if (string.IsNullOrEmpty(name))
            yield break;

        var methods = scope.CanCacheExtensionLookupResults ? GetOrAdd(name) : lookup(name);
        foreach (var method in methods)
            yield return method;
    }

    private ImmutableArray<MethodSymbol> GetOrAdd(string name)
    {
        var entries = _entries.Value;
        if (entries.TryGetValue(name, out var existing))
            return existing.Value;

        return entries.GetOrAdd(name, CreateEntry(name)).Value;
    }

    private Lazy<ImmutableArray<MethodSymbol>> CreateEntry(string name) => new(() => lookup(name));
}
