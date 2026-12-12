using System.Collections.Generic;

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

internal struct UnionCaseLookup(string name, int? typeArgumentCount, bool firstOnly)
{
    private NamedTypeSymbol? _first;
    private TypeSymbol? _firstDefinition;
    private NamedTypeSymbol? _second;

    internal static NamedTypeSymbol? FindFirst(UnionCaseScope scope, Symbol? containing, string name, int? typeArgumentCount)
    {
        var lookup = new UnionCaseLookup(name, typeArgumentCount, firstOnly: true);
        lookup.Search(scope, containing);
        return lookup._first;
    }

    internal static (NamedTypeSymbol First, NamedTypeSymbol Second)? FindAmbiguity(
        UnionCaseScope scope, Symbol? containing, string name, int? typeArgumentCount)
    {
        var lookup = new UnionCaseLookup(name, typeArgumentCount, firstOnly: false);
        lookup.Search(scope, containing);
        return lookup._second is { } second ? (lookup._first!, second) : null;
    }

    private void Search(UnionCaseScope scope, Symbol? containing)
    {
        // Lexical cases precede imported bootstrap companions.
        for (var owner = containing as NamedTypeSymbol ?? containing?.ContainingType; owner is not null; owner = owner.ContainingType)
        {
            if (SearchCarrier(owner))
                return;
        }

        for (UnionCaseScope? current = scope; current is not null; current = current.ParentScope)
        {
            if (current is UnionCaseImports imports && SearchImports(imports))
                return;
        }
    }

    private bool SearchImports(UnionCaseImports imports)
    {
        // Only wildcard imports open a carrier's cases.
        var scopes = imports.GetImportedNamespacesOrTypeScopes();
        for (var i = 0; i < scopes.Count; i++)
        {
            var carrier = scopes[i] switch
            {
                NamedTypeSymbol named => named,
                NamespaceSymbol ns => imports.ResolveTypeFromNamespaceName(ns) as NamedTypeSymbol,
                _ => null
            };
            if (carrier is not null && SearchCarrier(carrier))
                return true;
        }

        var types = imports.GetImportedTypes();
        for (var i = 0; i < types.Count; i++)
        {
            if (types[i] is NamedTypeSymbol direct && direct.Name == name &&
                direct.TryGetUnionCase() is not null && Accept(direct))
                return true;
        }

        if (imports.GetAliases().TryGetValue(name, out var aliases))
        {
            for (var i = 0; i < aliases.Count; i++)
            {
                var item = aliases[i];
                if (item.Name == name && item.UnderlyingSymbol is NamedTypeSymbol target &&
                    target.TryGetUnionCase() is not null && Accept(target))
                    return true;
            }
        }

        return false;
    }

    private bool SearchCarrier(NamedTypeSymbol carrier)
    {
        if (carrier.TryGetUnion() is not { } union)
            return false;

        foreach (var item in union.DeclaredCaseTypes)
        {
            if (item.Name == name && Accept(item))
                return true;
        }
        return false;
    }

    // Stop at the first match for existence checks or the first distinct pair for diagnostics.
    private bool Accept(NamedTypeSymbol item)
    {
        if (typeArgumentCount is int expected && item.Arity != expected)
            return false;

        if (_first is not { } first)
        {
            _first = item;
            return firstOnly;
        }

        if (ReferenceEquals(first, item))
            return false;

        _firstDefinition ??= first.OriginalDefinition ?? first;
        if (ReferenceEquals(_firstDefinition, item.OriginalDefinition ?? item))
            return false;

        _second = item;
        return true;
    }
}
