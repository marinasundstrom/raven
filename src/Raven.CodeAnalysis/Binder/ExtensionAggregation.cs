using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExtensionSearch : ExtensionLookupServices
{
    IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name);
}

// The cache has already validated the request. Collect this scope before opening its parent.
internal readonly struct ExtensionAggregation(
    ExtensionScopeLookupServices services,
    ExtensionSearch? parent,
    NamespaceSymbol? currentNamespace,
    IReadOnlyList<NamespaceOrTypeSymbol> scopes,
    IReadOnlyList<TypeSymbol> types)
{
    internal ImmutableArray<MethodSymbol> MethodsByName(string name)
    {
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        if (currentNamespace is not null)
            candidates.AddRange(ExtensionScopeLookup.MethodsByName(services, currentNamespace, name));
        else
            candidates.AddImports(scopes, types, (services, name),
                static (query, scope) => ExtensionScopeLookup.MethodsByName(query.services, scope, query.name));

        if (parent is not null)
            candidates.AddRange(parent.LookupExtensionMethodsByName(name));
        return candidates.ToImmutable();
    }

    internal ImmutableArray<MethodSymbol> Methods(string? name, TypeSymbol receiver, bool partial, bool isStatic)
    {
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        if (currentNamespace is not null)
            candidates.AddRange(ExtensionScopeLookup.Methods(services, currentNamespace, name, receiver, partial, isStatic));
        else
            candidates.AddImports(scopes, types, (services, name, receiver, partial, isStatic),
                static (query, scope) => ExtensionScopeLookup.Methods(query.services, scope, query.name, query.receiver, query.partial, query.isStatic));

        if (parent is not null)
            candidates.AddRange(isStatic
                ? parent.LookupExtensionStaticMethods(name, receiver, partial)
                : parent.LookupExtensionMethods(name, receiver, partial));
        return candidates.ToImmutable();
    }

    internal ImmutableArray<PropertySymbol> Properties(string? name, TypeSymbol receiver, bool partial, bool isStatic)
    {
        var candidates = new ExtensionCandidateBuilder<PropertySymbol>();
        if (currentNamespace is not null)
            candidates.AddRange(ExtensionScopeLookup.Properties(services, currentNamespace, name, receiver, partial, isStatic));
        else
            candidates.AddImports(scopes, types, (services, name, receiver, partial, isStatic),
                static (query, scope) => ExtensionScopeLookup.Properties(query.services, scope, query.name, query.receiver, query.partial, query.isStatic));

        if (parent is not null)
            candidates.AddRange(isStatic
                ? parent.LookupExtensionStaticProperties(name, receiver, partial)
                : parent.LookupExtensionProperties(name, receiver, partial));
        return candidates.ToImmutable();
    }
}
