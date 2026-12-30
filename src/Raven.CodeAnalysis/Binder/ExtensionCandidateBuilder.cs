using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

// Local to one lookup. Keep the first candidate until a second requires deduplication.
internal struct ExtensionCandidateBuilder<TMember> where TMember : class, Symbol
{
    private TMember? _first;
    private HashSet<string>? _seen;
    private ImmutableArray<TMember>.Builder? _members;

    public void AddImports<TState>(
        IReadOnlyList<NamespaceOrTypeSymbol> scopes,
        IReadOnlyList<TypeSymbol> types,
        TState state,
        Func<TState, NamespaceOrTypeSymbol, IEnumerable<TMember>> lookup)
    {
        for (var i = 0; i < scopes.Count; i++)
            AddRange(lookup(state, scopes[i]));
        for (var i = 0; i < types.Count; i++)
            AddRange(lookup(state, types[i]));
    }

    public void AddRange(IEnumerable<TMember> candidates)
    {
        foreach (var member in candidates)
        {
            if (_first is null)
            {
                _first = member;
                continue;
            }

            _seen ??= new HashSet<string>(StringComparer.Ordinal) { _first.GetShallowLookupIdentityKey() };
            if (!_seen.Add(member.GetShallowLookupIdentityKey()))
                continue;

            if (_members is null)
            {
                _members = ImmutableArray.CreateBuilder<TMember>();
                _members.Add(_first);
            }
            _members.Add(member);
        }
    }

    public readonly ImmutableArray<TMember> ToImmutable()
        => _members?.ToImmutable() ?? (_first is null ? ImmutableArray<TMember>.Empty : ImmutableArray.Create(_first));
}
