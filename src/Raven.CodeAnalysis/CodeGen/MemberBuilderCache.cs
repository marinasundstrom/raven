using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class MemberBuilderCache
{
    private readonly Dictionary<SourceSymbol, MemberInfo> _definitions = new(SymbolEqualityComparer.Default);
    private readonly Dictionary<MemberBuilderCacheKey, MemberInfo> _constructed = new();

    public void Add(SourceSymbol symbol, MemberInfo member, ImmutableArray<TypeSymbol> substitution)
    {
        if (substitution.IsDefaultOrEmpty)
        {
            _definitions[symbol] = member;
            return;
        }

        // A method slot can resolve differently in a closure or state machine.
        foreach (var argument in substitution)
        {
            if (RuntimeGenericScope.HasMethodParameter(argument))
                return;
        }

        _constructed[new MemberBuilderCacheKey(symbol, substitution)] = member;
    }

    public bool ContainsDefinition(SourceSymbol symbol) => _definitions.ContainsKey(symbol);

    public bool TryGet(SourceSymbol symbol, ImmutableArray<TypeSymbol> substitution, [NotNullWhen(true)] out MemberInfo? member)
        => substitution.IsDefaultOrEmpty
            ? _definitions.TryGetValue(symbol, out member)
            : _constructed.TryGetValue(new MemberBuilderCacheKey(symbol, substitution), out member);
}

internal readonly struct MemberBuilderCacheKey : IEquatable<MemberBuilderCacheKey>
{
    public MemberBuilderCacheKey(SourceSymbol symbol, ImmutableArray<TypeSymbol> substitution)
    {
        Symbol = symbol ?? throw new ArgumentNullException(nameof(symbol));
        Substitution = substitution;
    }

    public SourceSymbol Symbol { get; }

    public ImmutableArray<TypeSymbol> Substitution { get; }

    public bool Equals(MemberBuilderCacheKey other)
    {
        if (!SymbolEqualityComparer.Default.Equals(Symbol, other.Symbol))
            return false;

        if (Substitution.IsDefaultOrEmpty || other.Substitution.IsDefaultOrEmpty)
            return Substitution.IsDefaultOrEmpty && other.Substitution.IsDefaultOrEmpty;

        if (Substitution.Length != other.Substitution.Length)
            return false;

        for (var i = 0; i < Substitution.Length; i++)
        {
            if (!SymbolEqualityComparer.Default.Equals(Substitution[i], other.Substitution[i]))
                return false;
        }

        return true;
    }

    public override bool Equals(object? obj)
        => obj is MemberBuilderCacheKey other && Equals(other);

    public static bool operator ==(MemberBuilderCacheKey left, MemberBuilderCacheKey right) => left.Equals(right);

    public static bool operator !=(MemberBuilderCacheKey left, MemberBuilderCacheKey right) => !left.Equals(right);

    public override int GetHashCode()
    {
        var hash = SymbolEqualityComparer.Default.GetHashCode(Symbol);

        if (!Substitution.IsDefaultOrEmpty)
        {
            for (var i = 0; i < Substitution.Length; i++)
            {
                hash = HashCode.Combine(hash, SymbolEqualityComparer.Default.GetHashCode(Substitution[i]));
            }
        }

        return hash;
    }
}
