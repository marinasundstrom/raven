using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

[Flags]
public enum ExtensionMemberKinds
{
    None = 0,
    InstanceMethods = 1 << 0,
    InstanceProperties = 1 << 1,
    StaticMethods = 1 << 2,
    StaticProperties = 1 << 3,
    All = InstanceMethods | InstanceProperties | StaticMethods | StaticProperties,
}

public readonly record struct ExtensionMemberLookupResult
{
    public static ExtensionMemberLookupResult Empty => default;

    private readonly ImmutableArray<MethodSymbol> _instanceMethods;
    private readonly ImmutableArray<PropertySymbol> _instanceProperties;
    private readonly ImmutableArray<MethodSymbol> _staticMethods;
    private readonly ImmutableArray<PropertySymbol> _staticProperties;

    public ExtensionMemberLookupResult(
        ImmutableArray<MethodSymbol> instanceMethods,
        ImmutableArray<PropertySymbol> instanceProperties,
        ImmutableArray<MethodSymbol> staticMethods,
        ImmutableArray<PropertySymbol> staticProperties)
    {
        _instanceMethods = instanceMethods.IsDefaultOrEmpty ? default : instanceMethods;
        _instanceProperties = instanceProperties.IsDefaultOrEmpty ? default : instanceProperties;
        _staticMethods = staticMethods.IsDefaultOrEmpty ? default : staticMethods;
        _staticProperties = staticProperties.IsDefaultOrEmpty ? default : staticProperties;
    }

    public ImmutableArray<MethodSymbol> InstanceMethods
        => _instanceMethods.IsDefault ? ImmutableArray<MethodSymbol>.Empty : _instanceMethods;

    public ImmutableArray<PropertySymbol> InstanceProperties
        => _instanceProperties.IsDefault ? ImmutableArray<PropertySymbol>.Empty : _instanceProperties;

    public ImmutableArray<MethodSymbol> StaticMethods
        => _staticMethods.IsDefault ? ImmutableArray<MethodSymbol>.Empty : _staticMethods;

    public ImmutableArray<PropertySymbol> StaticProperties
        => _staticProperties.IsDefault ? ImmutableArray<PropertySymbol>.Empty : _staticProperties;

    public bool IsEmpty => _instanceMethods.IsDefault && _instanceProperties.IsDefault &&
        _staticMethods.IsDefault && _staticProperties.IsDefault;
}

internal interface ExtensionLookupServices
{
    IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches);
    bool TryGetCachedExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches, out ImmutableArray<MethodSymbol> members);

    IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches);
    bool TryGetCachedExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches, out ImmutableArray<PropertySymbol> members);

    IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches);
    bool TryGetCachedExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches, out ImmutableArray<MethodSymbol> members);

    IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches);
    bool TryGetCachedExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches, out ImmutableArray<PropertySymbol> members);
}

internal static class ExtensionMemberLookup
{
    public static ExtensionMemberLookupResult Lookup(
        ExtensionLookupServices binder,
        TypeSymbol? receiverType,
        string? name = null,
        bool includePartialMatches = false,
        ExtensionMemberKinds kinds = ExtensionMemberKinds.All)
    {
        ArgumentNullException.ThrowIfNull(binder);

        if (receiverType is null || receiverType.TypeKind == TypeKind.Error || kinds == ExtensionMemberKinds.None)
            return ExtensionMemberLookupResult.Empty;

        var instanceMethods = kinds.HasFlag(ExtensionMemberKinds.InstanceMethods)
            ? DistinctSymbols(binder.LookupExtensionMethods(name, receiverType, includePartialMatches))
            : ImmutableArray<MethodSymbol>.Empty;

        var instanceProperties = kinds.HasFlag(ExtensionMemberKinds.InstanceProperties)
            ? DistinctSymbols(binder.LookupExtensionProperties(name, receiverType, includePartialMatches))
            : ImmutableArray<PropertySymbol>.Empty;

        var staticMethods = kinds.HasFlag(ExtensionMemberKinds.StaticMethods)
            ? DistinctSymbols(binder.LookupExtensionStaticMethods(name, receiverType, includePartialMatches))
            : ImmutableArray<MethodSymbol>.Empty;

        var staticProperties = kinds.HasFlag(ExtensionMemberKinds.StaticProperties)
            ? DistinctSymbols(binder.LookupExtensionStaticProperties(name, receiverType, includePartialMatches))
            : ImmutableArray<PropertySymbol>.Empty;

        return new ExtensionMemberLookupResult(instanceMethods, instanceProperties, staticMethods, staticProperties);
    }

    public static bool TryGetCached(
        ExtensionLookupServices binder,
        TypeSymbol? receiverType,
        out ExtensionMemberLookupResult result,
        string? name = null,
        bool includePartialMatches = false,
        ExtensionMemberKinds kinds = ExtensionMemberKinds.All)
    {
        ArgumentNullException.ThrowIfNull(binder);

        result = ExtensionMemberLookupResult.Empty;
        if (receiverType is null || receiverType.TypeKind == TypeKind.Error || kinds == ExtensionMemberKinds.None)
            return false;

        var complete = true;
        var instanceMethods = ImmutableArray<MethodSymbol>.Empty;
        var instanceProperties = ImmutableArray<PropertySymbol>.Empty;
        var staticMethods = ImmutableArray<MethodSymbol>.Empty;
        var staticProperties = ImmutableArray<PropertySymbol>.Empty;

        if (kinds.HasFlag(ExtensionMemberKinds.InstanceMethods))
        {
            if (binder.TryGetCachedExtensionMethods(name, receiverType, includePartialMatches, out var cached))
                instanceMethods = DistinctCached(cached);
            else
                complete = false;
        }

        if (kinds.HasFlag(ExtensionMemberKinds.InstanceProperties))
        {
            if (binder.TryGetCachedExtensionProperties(name, receiverType, includePartialMatches, out var cached))
                instanceProperties = DistinctCached(cached);
            else
                complete = false;
        }

        if (kinds.HasFlag(ExtensionMemberKinds.StaticMethods))
        {
            if (binder.TryGetCachedExtensionStaticMethods(name, receiverType, includePartialMatches, out var cached))
                staticMethods = DistinctCached(cached);
            else
                complete = false;
        }

        if (kinds.HasFlag(ExtensionMemberKinds.StaticProperties))
        {
            if (binder.TryGetCachedExtensionStaticProperties(name, receiverType, includePartialMatches, out var cached))
                staticProperties = DistinctCached(cached);
            else
                complete = false;
        }

        result = new ExtensionMemberLookupResult(instanceMethods, instanceProperties, staticMethods, staticProperties);
        return complete;
    }

    private static ImmutableArray<TSymbol> DistinctCached<TSymbol>(ImmutableArray<TSymbol> symbols)
        where TSymbol : class, Symbol
    {
        if (symbols.IsDefaultOrEmpty)
            return ImmutableArray<TSymbol>.Empty;
        if (symbols.Length == 1)
            return symbols;

        var seen = new HashSet<string>(StringComparer.Ordinal);
        for (var i = 0; i < symbols.Length; i++)
        {
            if (seen.Add(symbols[i].GetShallowLookupIdentityKey()))
                continue;

            // Copy the unique prefix only when there is a duplicate to remove.
            var builder = ImmutableArray.CreateBuilder<TSymbol>(symbols.Length - 1);
            builder.AddRange(symbols, i);
            for (var j = i + 1; j < symbols.Length; j++)
            {
                if (seen.Add(symbols[j].GetShallowLookupIdentityKey()))
                    builder.Add(symbols[j]);
            }
            return builder.ToImmutable();
        }
        return symbols;
    }

    private static ImmutableArray<TSymbol> DistinctSymbols<TSymbol>(IEnumerable<TSymbol> symbols)
        where TSymbol : class, Symbol
    {
        if (symbols is ImmutableArray<TSymbol> cached)
            return DistinctCached(cached);

        using var iterator = symbols.GetEnumerator();
        if (!iterator.MoveNext())
            return ImmutableArray<TSymbol>.Empty;
        var first = iterator.Current;
        if (!iterator.MoveNext())
            return ImmutableArray.Create(first);

        var seen = new HashSet<string>(StringComparer.Ordinal) { first.GetShallowLookupIdentityKey() };
        var builder = ImmutableArray.CreateBuilder<TSymbol>();
        builder.Add(first);
        do
        {
            var symbol = iterator.Current;
            if (seen.Add(symbol.GetShallowLookupIdentityKey()))
                builder.Add(symbol);
        } while (iterator.MoveNext());

        return builder.ToImmutable();
    }
}
