using System;
using System.Collections.Concurrent;
using System.Runtime.CompilerServices;

namespace Raven.CodeAnalysis;

internal interface UncachedConversionServices
{
    Conversion ClassifyUncached(TypeSymbol source, TypeSymbol destination, bool includeUserDefined);
}

internal sealed class ConversionCache
{
    private readonly ConcurrentDictionary<Key, Conversion> _entries = new();

    internal Conversion Classify(UncachedConversionServices host, TypeSymbol source, TypeSymbol destination,
        bool includeUserDefined, bool canCache)
    {
        // Provisional queries must neither consume nor publish completed answers.
        if (!canCache)
            return host.ClassifyUncached(source, destination, includeUserDefined);

        var key = new Key(source, destination, includeUserDefined);
        if (_entries.TryGetValue(key, out var cached))
            return cached;

        var result = host.ClassifyUncached(source, destination, includeUserDefined);
        return _entries.GetOrAdd(key, result);
    }

    // Semantic equality erases aliases, including those inside managed addresses,
    // and can equate distinct nullable ABI projections. Preserve the actual endpoints.
    private readonly struct Key(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) : IEquatable<Key>
    {
        private TypeSymbol Source { get; } = source;
        private TypeSymbol Destination { get; } = destination;
        private bool IncludeUserDefined { get; } = includeUserDefined;

        public bool Equals(Key other) => IncludeUserDefined == other.IncludeUserDefined &&
            ReferenceEquals(Source, other.Source) && ReferenceEquals(Destination, other.Destination);

        public override bool Equals(object? obj) => obj is Key other && Equals(other);

        public override int GetHashCode() => HashCode.Combine(
            RuntimeHelpers.GetHashCode(Source), RuntimeHelpers.GetHashCode(Destination), IncludeUserDefined);
    }
}
