using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface NameLookup
{
    NamespaceSymbol? CurrentNamespace { get; }
    TypeSymbol? LookupType(string name);
    NamespaceSymbol? LookupNamespace(string name);
    IEnumerable<Symbol> LookupSymbols(string name);
}

internal interface BinderLookupServices
{
    NamespaceSymbol? CurrentNamespace { get; }
    NameLookup? ParentLookup { get; }
    CompilationLookupServices Compilation { get; }
    CompilationSymbolLookup SymbolLookup { get; }
    AssemblySymbol Assembly { get; }
}

internal static class NamespaceScopeLookup
{
    internal static TypeSymbol? TypeInNamespace(BinderLookupServices services, NamespaceSymbol? scope,
        string name, bool includeGlobalFallback)
    {
        if (!services.Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed &&
            scope?.LookupType(name) is { } declared)
            return declared;

        return services.SymbolLookup.LookupTypeSourceFirst(scope, name, includeGlobalFallback);
    }

    // Dotted declarations can skip intermediate binders. Include the parent namespace
    // but give its imports a chance before searching any farther.
    private static TypeSymbol? FindLocalType(BinderLookupServices services, string name)
    {
        var boundary = services.ParentLookup?.CurrentNamespace?.ToMetadataName();
        for (var scope = services.CurrentNamespace; scope is not null; scope = scope.ContainingNamespace)
        {
            if (TypeInNamespace(services, scope, name, includeGlobalFallback: false) is { } type)
                return type;
            if (scope.ToMetadataName() == boundary)
                break;
        }
        return null;
    }

    internal static TypeSymbol? LookupType(BinderLookupServices services, string name)
        => FindLocalType(services, name) ?? services.ParentLookup?.LookupType(name);

    internal static NamespaceSymbol? LookupNamespace(BinderLookupServices services, string name)
    {
        var boundary = services.ParentLookup?.CurrentNamespace?.ToMetadataName();
        for (var scope = services.CurrentNamespace; scope is not null; scope = scope.ContainingNamespace)
        {
            if (services.SymbolLookup.LookupNamespaceSourceFirst(scope, name, includeGlobalFallback: false) is { } result)
                return result;
            if (scope.ToMetadataName() == boundary)
                break;
        }
        return services.ParentLookup?.LookupNamespace(name);
    }

    internal static IEnumerable<Symbol> LookupSymbols(BinderLookupServices services, string name)
    {
        if (FindLocalType(services, name) is { } type)
        {
            yield return type;
            // Keep arity alternatives from the winning namespace only.
            foreach (var sibling in type.ContainingNamespace?.GetTypeMembers(name) ?? [])
                if (!SymbolEqualityComparer.Default.Equals(sibling, type))
                    yield return sibling;
            yield break;
        }

        if (services.ParentLookup is { } parent)
            foreach (var symbol in parent.LookupSymbols(name))
                yield return symbol;
    }
}

internal readonly struct ImportScopeLookup(
    BinderLookupServices services,
    IReadOnlyList<NamespaceOrTypeSymbol> scopes,
    IReadOnlyList<TypeSymbol> types,
    IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> aliases)
{
    internal TypeSymbol? LookupType(string name)
    {
        if (aliases.TryGetValue(name, out var matches))
        {
            for (var i = 0; i < matches.Count; i++)
                if (matches[i] is TypeSymbol alias)
                    return alias;
            return null;
        }

        if (LookupTypeInScope(services.CurrentNamespace, name) is { } declared)
            return declared;

        for (var i = 0; i < types.Count; i++)
        {
            var type = types[i];
            if (IsImportedTypeName(type, name))
                return type;
        }

        for (var i = 0; i < scopes.Count; i++)
            if (LookupTypeInScope(scopes[i], name) is { } imported)
                return imported;

        return services.ParentLookup?.LookupType(name);
    }

    internal NamespaceSymbol? LookupNamespace(string name)
    {
        if (aliases.TryGetValue(name, out var matches))
        {
            for (var i = 0; i < matches.Count; i++)
                if (matches[i] is NamespaceSymbol alias)
                    return alias;
            return null;
        }

        for (var i = 0; i < scopes.Count; i++)
            if (scopes[i] is NamespaceSymbol ns && ns.LookupNamespace(name) is { } child)
                return child;

        return services.ParentLookup?.LookupNamespace(name);
    }

    internal TypeSymbol? LookupTypeInScope(NamespaceOrTypeSymbol? scope, string name)
    {
        if (scope is null)
            return null;

        var compilation = services.Compilation;
        if (scope is NamespaceSymbol ns && compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
        {
            if (compilation.DeclareIndexedSourceType(ns, name) is { } indexed)
                return indexed;
            if (ns is SourceNamespaceSymbol source)
                return source.LookupTypeDeclared(name);
        }

        var type = scope.LookupType(name);
        return scope is NamespaceSymbol && type is NamedTypeSymbol named &&
            !SymbolEqualityComparer.Default.Equals(named.ContainingAssembly, services.Assembly)
            ? compilation.GetTypeByMetadataName(named.ToFullyQualifiedMetadataName())
            : type;
    }

    internal static bool IsImportedTypeName(TypeSymbol type, string name)
    {
        if (type.Name == name)
            return true;
        if (type is not NamedTypeSymbol named)
            return false;

        var metadataName = named.MetadataName;
        var tick = metadataName.IndexOf('`');
        return tick > 0 && tick == name.Length && metadataName.StartsWith(name, StringComparison.Ordinal);
    }
}
