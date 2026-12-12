using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ImportMemberServices : BinderLookupServices
{
    ImmutableArray<Symbol> GetImportedNamespaceMembers(NamespaceSymbol scope, string name);
    IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches);
    IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches);
}

internal static class ImportMemberLookup
{
    internal static IEnumerable<Symbol> LookupSymbols(ImportMemberServices services,
        IReadOnlyList<NamespaceOrTypeSymbol> scopes, IReadOnlyList<TypeSymbol> types,
        IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> aliases, string name)
    {
        if (aliases.TryGetValue(name, out var symbols))
            return symbols;

        var imports = new ImportScopeLookup(services, scopes, types, aliases);
        // Local types hide imported types, but not imported static factories.
        // Leave unrelated namespaces unopened and defer the rest of the local family.
        if (services.CurrentNamespace is { } current && imports.LookupTypeInScope(current, name) is { } declared)
        {
            List<Symbol>? values = null;
            for (var i = 0; i < scopes.Count; i++)
            {
                if (scopes[i] is not TypeSymbol type)
                    continue;

                values ??= [];
                foreach (var member in Members(services, type, name))
                    if (member is not NamespaceOrTypeSymbol)
                        values.Add(member);
                values.AddRange(services.LookupExtensionStaticMethods(name, type, false));
                values.AddRange(services.LookupExtensionStaticProperties(name, type, false));
            }

            return values is { Count: > 0 }
                ? values.Distinct(SymbolEqualityComparer.Default)
                : LocalTypes(services, current, declared, name).Distinct(SymbolEqualityComparer.Default);
        }

        if (scopes.Count == 0 && types.Count == 0)
            return services.ParentLookup?.LookupSymbols(name) ?? [];

        var results = new List<Symbol>();
        var seen = new HashSet<Symbol>();
        for (var i = 0; i < scopes.Count; i++)
        {
            var scope = scopes[i];
            foreach (var member in Members(services, scope, name))
                if (seen.Add(member))
                    results.Add(member);

            if (imports.LookupTypeInScope(scope, name) is { } found && seen.Add(found))
                results.Add(found);

            var receiver = scope as TypeSymbol;
            if (receiver is null && scope is NamespaceSymbol ns)
            {
                receiver = ResolveTypeFromNamespaceName(services, ns);
                if (receiver is not null)
                    foreach (var member in Members(services, receiver, name))
                        if (seen.Add(member))
                            results.Add(member);
            }

            if (receiver is null)
                continue;
            foreach (var method in services.LookupExtensionStaticMethods(name, receiver, false))
                if (seen.Add(method))
                    results.Add(method);
            foreach (var property in services.LookupExtensionStaticProperties(name, receiver, false))
                if (seen.Add(property))
                    results.Add(property);
        }

        for (var i = 0; i < types.Count; i++)
        {
            var type = types[i];
            if (ImportScopeLookup.IsImportedTypeName(type, name) && seen.Add(type))
                results.Add(type);
        }

        return results.Count > 0 ? results : services.ParentLookup?.LookupSymbols(name) ?? [];
    }

    private static IEnumerable<Symbol> LocalTypes(ImportMemberServices services, NamespaceSymbol scope, TypeSymbol declared, string name)
    {
        yield return declared;
        foreach (var member in Members(services, scope, name))
            if (member is TypeSymbol)
                yield return member;
    }

    private static IEnumerable<Symbol> Members(ImportMemberServices services, NamespaceOrTypeSymbol scope, string name)
    {
        var typeScope = scope is TypeSymbol;
        foreach (var member in scope.GetMembers(name))
        {
            if (typeScope && !IsImportableTypeScopeMember(member))
                continue;
            if (CanonicalMember(services, scope, member) is { } selected)
                yield return selected;
        }

        if (scope is NamedTypeSymbol named && named.TryGetUnion() is { } union)
            foreach (var caseType in union.DeclaredCaseTypes)
                if (caseType.Name == name)
                    yield return caseType;

        if (scope is NamespaceSymbol ns)
            foreach (var member in services.GetImportedNamespaceMembers(ns, name))
                if (CanonicalMember(services, ns, member) is { } selected)
                    yield return selected;
    }

    private static Symbol? CanonicalMember(ImportMemberServices services, NamespaceOrTypeSymbol scope, Symbol member)
        => scope is NamespaceSymbol && member is NamedTypeSymbol type &&
           !SymbolEqualityComparer.Default.Equals(type.ContainingAssembly, services.Assembly)
            ? services.Compilation.GetTypeByMetadataName(type.ToFullyQualifiedMetadataName())
            : member;

    internal static bool IsImportableTypeScopeMember(Symbol member)
        => member switch
        {
            NamespaceOrTypeSymbol => true,
            FieldSymbol field => field.IsStatic || field.IsConst,
            PropertySymbol property => property.IsStatic,
            EventSymbol @event => @event.IsStatic,
            MethodSymbol method => method.IsStatic && !method.IsConstructor,
            _ => false
        };

    internal static TypeSymbol? ResolveTypeFromNamespaceName(BinderLookupServices services, NamespaceSymbol scope)
    {
        var name = scope.ToString();
        if (string.IsNullOrEmpty(name))
            return null;

        var lookup = services.SymbolLookup;
        var suppressed = services.Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed;
        TypeSymbol? type = suppressed
            ? lookup.GetTypeByMetadataNameMetadataOnly(name)
            : lookup.GetTypeByMetadataNameSourceFirst(name);
        type ??= ResolveContainingType(lookup, name, suppressed);

        return type is UnionCompanionSymbol companion && companion.TryGetAssociatedUnion(out var union)
            ? (TypeSymbol)union
            : type;
    }

    private static TypeSymbol? ResolveContainingType(CompilationSymbolLookup lookup, string name, bool suppressed)
    {
        var lastDot = name.LastIndexOf('.');
        if (lastDot <= 0 || lastDot == name.Length - 1)
            return null;

        var ns = lookup.GetNamespace(name[..lastDot]);
        var typeName = name[(lastDot + 1)..];
        if (!suppressed && lookup.LookupTypeSourceFirst(ns, typeName) is { } found)
            return found;
        if (ns is not null)
            foreach (var member in ns.GetMembers(typeName))
                if (member is TypeSymbol type)
                    return type;
        return null;
    }
}
