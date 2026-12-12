using System;
using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct BinderExtensionLookupKey(string? Name, string ReceiverIdentity, bool IncludePartialMatches);

internal sealed class BinderExtensionCache<TMember>(Func<string?, TypeSymbol, bool, ImmutableArray<TMember>> lookup)
{
    private readonly Lazy<ConcurrentDictionary<BinderExtensionLookupKey, Lazy<ImmutableArray<TMember>>>> _entries = new();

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
