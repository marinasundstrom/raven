using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NamespaceLookupServices
{
    void EnsureSetup();
    NamespaceSymbol GlobalNamespace { get; }
    ImmutableArray<AssemblySymbol> References { get; }
    bool SourceDeclarationsComplete { get; }
}

public partial class Compilation
{
    private readonly Dictionary<string, SynthesizedNamespaceMembersClassSymbol> _namespaceMembersContainers = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, NamespaceSymbol?> _namespaceSymbolCache = new(StringComparer.Ordinal);

    internal SynthesizedNamespaceMembersClassSymbol GetOrCreateNamespaceMembersContainer(
        IntrinsicTypeServices services, SourceNamespaceSymbol targetNamespace, SyntaxNode declaration, bool usesNativeMemberIdentity)
    {
        var key = GetNamespaceMetadataName(targetNamespace);
        if (_namespaceMembersContainers.TryGetValue(key, out var existing))
        {
            var tree = declaration.SyntaxTree;
            var span = declaration.Span;
            foreach (var reference in existing.DeclaringSyntaxReferences)
            {
                if (reference.SyntaxTree == tree && reference.Span == span)
                    return existing;
            }

            existing.AddDeclaration(declaration.GetLocation(), declaration.GetReference());
            return existing;
        }

        var container = new SynthesizedNamespaceMembersClassSymbol(services, targetNamespace,
            [declaration.GetLocation()], [declaration.GetReference()], usesNativeMemberIdentity);
        _namespaceMembersContainers[key] = container;
        return container;
    }

    internal NamedTypeSymbol? GetNamespaceMembersContainer(NamespaceSymbol namespaceSymbol)
        => namespaceSymbol.AsSourceNamespace() is { } source &&
            _namespaceMembersContainers.TryGetValue(GetNamespaceMetadataName(source), out var existing)
            ? existing : null;

    internal ImmutableArray<Symbol> LookupNamespaceMembers(
        NamespaceLookupServices services, NamespaceSymbol namespaceSymbol, string? name, bool includeNamespaceMemberImports)
    {
        if (!includeNamespaceMemberImports)
            return [];

        // Qualified source lookup must see the same merged namespace as imports.
        if (namespaceSymbol is SourceNamespaceSymbol)
            namespaceSymbol = GetNamespaceSymbolCached(services, GetNamespaceMetadataName(namespaceSymbol)) ?? namespaceSymbol;

        return NamespaceMemberLookup.Lookup(namespaceSymbol, GetNamespaceMembersContainer(namespaceSymbol), name);
    }

    internal bool IsNamespaceMemberContainer(NamedTypeSymbol type)
        => NamespaceMemberLookup.IsContainer(type);

    private static string GetNamespaceMetadataName(NamespaceSymbol namespaceSymbol)
        => namespaceSymbol.IsGlobalNamespace ? string.Empty : namespaceSymbol.ToMetadataName() ?? string.Empty;

    internal NamespaceSymbol? GetNamespaceSymbolCached(NamespaceLookupServices services, string? ns)
    {
        services.EnsureSetup();
        if (string.IsNullOrEmpty(ns))
            return services.GlobalNamespace;

        if (_namespaceSymbolCache.TryGetValue(ns, out var cached))
            return cached;

        var resolved = GetNamespaceSymbolUncached(services, ns);
        // A later declaration may still turn a miss into a hit.
        if (resolved is not null || services.SourceDeclarationsComplete)
            _namespaceSymbolCache.TryAdd(ns, resolved);

        return resolved;
    }

    internal void InvalidateNamespaceSymbolLookupCache() => _namespaceSymbolCache.Clear();

    private static NamespaceSymbol? GetNamespaceSymbolUncached(NamespaceLookupServices services, string ns)
    {
        var parts = ns.Split('.', StringSplitOptions.RemoveEmptyEntries);
        if (TryResolveNamespace(services.GlobalNamespace, parts) is { } result)
            return result;

        foreach (var reference in services.References)
        {
            if (TryResolveNamespace(reference.GlobalNamespace, parts) is { } candidate)
                return candidate;
        }

        return null;
    }

    private static NamespaceSymbol? TryResolveNamespace(NamespaceSymbol root, string[] parts)
    {
        var current = root;
        foreach (var part in parts)
        {
            var next = current.LookupNamespace(part) ?? current.GetMembers(part).OfType<NamespaceSymbol>().FirstOrDefault();
            if (next is null)
                return null;

            current = next;
        }

        return current;
    }
}
