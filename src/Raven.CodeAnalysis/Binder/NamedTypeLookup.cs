using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly record struct NamedTypeLookupResult(ImmutableArray<NamedTypeSymbol> Candidates)
{
    internal NamedTypeSymbol? Definition => Candidates.Length == 1 ? Candidates[0] : null;
    internal bool IsAmbiguous => Candidates.Length > 1;
}

internal static class NamedTypeLookup
{
    internal static NamedTypeLookupResult Find(CompilationLookupServices services, string[] parts,
        IReadOnlyList<NamespaceOrTypeSymbol> scopes, int? arity = null)
    {
        if (parts is null || parts.Length == 0)
            return new([]);

        var candidates = ImmutableArray.CreateBuilder<NamedTypeSymbol>(1);
        for (var i = 0; i < scopes.Count; i++)
            Collect(services, scopes[i], parts, arity, candidates);

        if (candidates.Count == 0)
        {
            var name = parts.Length == 1 ? parts[0] : string.Join(".", parts);
            if (LookupMetadata(services, WithArity(name, arity)) is { } fallback)
                candidates.Add(fallback);
        }

        return new(candidates.DrainToImmutable());
    }

    private static void Collect(CompilationLookupServices services, NamespaceOrTypeSymbol scope,
        string[] parts, int? arity, ImmutableArray<NamedTypeSymbol>.Builder candidates)
    {
        var current = scope;
        for (var i = 0; i < parts.Length; i++)
        {
            var part = parts[i];
            if (string.IsNullOrEmpty(part))
                return;

            var terminal = i == parts.Length - 1;
            var ns = current as NamespaceSymbol;
            if (!terminal && ns?.LookupNamespace(part) is { } child)
            {
                current = child;
                continue;
            }

            var members = current.GetMembers(part);
            if (!terminal && ns is not null && FindNamespace(members) is { } nested)
            {
                current = nested;
                continue;
            }

            var requested = terminal ? arity : null;
            if (terminal && requested is null && members.Length > 1 && HasNonGeneric(members))
                requested = 0;

            NamedTypeSymbol? first = null;
            foreach (var member in members)
            {
                if (member is not NamedTypeSymbol type || (requested is int count && type.Arity != count))
                    continue;

                var resolved = type;
                if (ns is not null && type.OriginalDefinition is not SourceNamedTypeSymbol)
                {
                    var name = type.ToFullyQualifiedMetadataName();
                    if (members.Length > 1 && HasSource(members, name))
                        continue;
                    resolved = LookupMetadata(services, name) ?? type;
                }

                var definition = resolved.ConstructedFrom as NamedTypeSymbol ?? resolved;
                if (terminal)
                    AddDistinct(candidates, definition);
                else if (first is not null && !SymbolEqualityComparer.Default.Equals(first, definition))
                    return;
                first = definition;
            }

            if (first is null && ns is not null)
            {
                first = LookupMissing(services, ns, part, requested, terminal);
                if (terminal && first is not null)
                    AddDistinct(candidates, first);
            }

            if (terminal || first is null)
                return;
            current = first;
        }
    }

    private static NamedTypeSymbol? LookupMissing(CompilationLookupServices services, NamespaceSymbol ns,
        string part, int? requested, bool terminal)
    {
        var type = services.IsSourceNamespaceLookupDeclarationCompletionSuppressed
            ? (ns as SourceNamespaceSymbol)?.LookupTypeDeclared(part)
            : ns.LookupType(part);
        if (type is NamedTypeSymbol named && (requested is null || named.Arity == requested))
        {
            var resolved = named.OriginalDefinition is SourceNamedTypeSymbol
                ? named : LookupMetadata(services, named.ToFullyQualifiedMetadataName()) ?? named;
            return resolved.ConstructedFrom as NamedTypeSymbol ?? resolved;
        }

        if (!terminal)
            return null;

        var prefix = ns.IsGlobalNamespace ? null : ns.ToMetadataName();
        var name = string.IsNullOrEmpty(prefix) ? part : prefix + "." + part;
        return LookupMetadata(services, WithArity(name, requested));
    }

    internal static string WithArity(string name, int? arity)
        => arity is > 0 ? $"{name}`{arity.Value}" : name;

    private static NamedTypeSymbol? LookupMetadata(CompilationLookupServices services, string name)
        => services.IsSourceNamespaceLookupDeclarationCompletionSuppressed
            ? services.TryGetMetadataReferenceTypeByMetadataName(name)
            : services.GetTypeByMetadataName(name);

    private static NamespaceSymbol? FindNamespace(ImmutableArray<Symbol> members)
    {
        foreach (var member in members)
            if (member is NamespaceSymbol ns)
                return ns;
        return null;
    }

    private static bool HasNonGeneric(ImmutableArray<Symbol> members)
    {
        foreach (var member in members)
            if (member is NamedTypeSymbol { Arity: 0 })
                return true;
        return false;
    }

    // Source declarations shadow their bootstrap metadata counterparts even during setup.
    private static bool HasSource(ImmutableArray<Symbol> members, string name)
    {
        foreach (var member in members)
            if (member is NamedTypeSymbol { OriginalDefinition: SourceNamedTypeSymbol } source &&
                source.ToFullyQualifiedMetadataName() == name)
                return true;
        return false;
    }

    private static void AddDistinct(ImmutableArray<NamedTypeSymbol>.Builder candidates, NamedTypeSymbol type)
    {
        // An open lookup keeps generic definitions for diagnostics only until
        // a non-generic match appears, even when it comes from another scope.
        if (candidates.Count > 0)
        {
            var generic = type.Arity != 0;
            if (generic != (candidates[0].Arity != 0))
            {
                if (generic)
                    return;
                candidates.Clear();
            }
        }

        foreach (var candidate in candidates)
            if (SymbolEqualityComparer.Default.Equals(candidate, type))
                return;
        candidates.Add(type);
    }
}
