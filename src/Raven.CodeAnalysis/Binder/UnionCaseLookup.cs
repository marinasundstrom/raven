using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface UnionCaseScope
{
    UnionCaseScope? ParentScope { get; }
}

internal interface UnionCaseImports : UnionCaseScope
{
    IReadOnlyList<NamespaceOrTypeSymbol> GetImportedNamespacesOrTypeScopes();
    IReadOnlyList<TypeSymbol> GetImportedTypes();
    IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> GetAliases();
    TypeSymbol? ResolveTypeFromNamespaceName(NamespaceSymbol scope);
}

internal struct UnionCaseLookup(string name, int? typeArgumentCount)
{
    private NamedTypeSymbol? _first;
    private HashSet<TypeSymbol>? _seen;
    private ImmutableArray<NamedTypeSymbol>.Builder? _members;

    internal static ImmutableArray<NamedTypeSymbol> Find(UnionCaseScope scope, Symbol? containing, string name, int? typeArgumentCount)
    {
        var candidates = new UnionCaseLookup(name, typeArgumentCount);
        // Lexical cases precede imported bootstrap companions.
        for (var owner = containing as NamedTypeSymbol ?? containing?.ContainingType; owner is not null; owner = owner.ContainingType)
            candidates.AddCarrier(owner);

        for (UnionCaseScope? current = scope; current is not null; current = current.ParentScope)
        {
            if (current is UnionCaseImports imports)
                candidates.AddImports(imports);
        }

        return candidates.ToImmutable();
    }

    private void AddImports(UnionCaseImports imports)
    {
        // Only wildcard imports open a carrier's cases.
        var scopes = imports.GetImportedNamespacesOrTypeScopes();
        for (var i = 0; i < scopes.Count; i++)
        {
            var scope = scopes[i];
            if (scope is NamedTypeSymbol carrier)
                AddCarrier(carrier);
            else if (scope is NamespaceSymbol ns && imports.ResolveTypeFromNamespaceName(ns) is NamedTypeSymbol resolved)
                AddCarrier(resolved);
        }

        var types = imports.GetImportedTypes();
        for (var i = 0; i < types.Count; i++)
        {
            if (types[i] is NamedTypeSymbol direct && direct.Name == name && direct.TryGetUnionCase() is not null)
                Add(direct);
        }

        if (imports.GetAliases().TryGetValue(name, out var aliases))
        {
            for (var i = 0; i < aliases.Count; i++)
            {
                var item = aliases[i];
                if (item.Name == name && item.UnderlyingSymbol is NamedTypeSymbol target && target.TryGetUnionCase() is not null)
                    Add(target);
            }
        }
    }

    private void AddCarrier(NamedTypeSymbol carrier)
    {
        if (carrier.TryGetUnion() is not { } union)
            return;

        foreach (var item in union.DeclaredCaseTypes)
        {
            if (item.Name == name)
                Add(item);
        }
    }

    private void Add(NamedTypeSymbol item)
    {
        if (typeArgumentCount is int expected && item.Arity != expected)
            return;

        if (_first is not { } first)
        {
            _first = item;
            return;
        }

        // Projections share a definition. A missing definition identifies only the instance itself.
        _seen ??= new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance) { first.OriginalDefinition ?? first };
        if (!_seen.Add(item.OriginalDefinition ?? item))
            return;

        if (_members is null)
        {
            _members = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
            _members.Add(first);
        }
        _members.Add(item);
    }

    private readonly ImmutableArray<NamedTypeSymbol> ToImmutable()
        => _members?.ToImmutable() ?? (_first is { } first ? [first] : []);
}
