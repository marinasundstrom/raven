using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExtensionScopeServices
{
    bool IsSourceNamespaceLookupDeclarationCompletionSuppressed { get; }

    void EnsureSourceExtensionScopeDeclared(NamespaceSymbol scope);

    ImmutableArray<NamedTypeSymbol> GetExtensionContainers(NamespaceSymbol scope, string name, ExtensionMemberKinds kind);
}

internal static class ExtensionScopeDiscovery
{
    internal static IEnumerable<Symbol> Enumerate(ExtensionScopeServices services, NamespaceOrTypeSymbol scope,
        string? name, bool includePartialMatches, ExtensionMemberKinds kind)
    {
        if (scope is NamedTypeSymbol type)
        {
            foreach (var member in Visit(services, type, name, includePartialMatches, kind, true))
                yield return member;
            yield break;
        }

        if (scope is not NamespaceSymbol ns)
            yield break;

        services.EnsureSourceExtensionScopeDeclared(ns);
        if (!string.IsNullOrEmpty(name) && !includePartialMatches)
        {
            // The index already identifies individual containers, including nested ones.
            foreach (var container in services.GetExtensionContainers(ns, name, kind))
            {
                foreach (var member in Visit(services, container, name, false, kind, false))
                    yield return member;
            }

            if (kind == ExtensionMemberKinds.InstanceMethods
                ? ns is not SourceNamespaceSymbol || services.IsSourceNamespaceLookupDeclarationCompletionSuppressed
                : ns is SourceNamespaceSymbol)
                yield break;
        }

        foreach (var candidate in ns.GetMembers())
        {
            if (candidate is not NamedTypeSymbol root)
                continue;

            foreach (var member in Visit(services, root, name, includePartialMatches, kind, true))
                yield return member;
        }
    }

    private static IEnumerable<Symbol> Visit(ExtensionScopeServices services, NamedTypeSymbol type,
        string? name, bool partial, ExtensionMemberKinds kind, bool descend)
    {
        var discovery = type as INestedTypeDiscovery;
        var scanNested = descend && discovery is null;
        var inspect = kind is not (ExtensionMemberKinds.StaticMethods or ExtensionMemberKinds.StaticProperties)
            || ExtensionMemberFacts.HasStaticExtensionMembers(type);
        var members = ImmutableArray<Symbol>.Empty;
        if (inspect || scanNested)
        {
            // A filtered member list cannot tell us which other types to visit.
            var filter = partial || scanNested || string.IsNullOrEmpty(name) ? null : name;
            if (type is SourceNamedTypeSymbol source && services.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
                members = filter is null ? source.GetDeclaredMembersWithoutEnsuring() : source.GetDeclaredMembersWithoutEnsuring(filter);
            else
                members = filter is null ? type.GetMembers() : type.GetMembers(filter);
        }

        if (inspect)
        {
            foreach (var member in members)
            {
                if (!string.IsNullOrEmpty(name) && !(partial ? member.Name.StartsWith(name, StringComparison.Ordinal) : member.Name == name))
                    continue;

                if (Matches(member, kind))
                    yield return member;
            }
        }

        if (!descend)
            yield break;

        if (discovery is not null)
        {
            foreach (var nested in discovery.GetNestedTypesForDiscovery())
            {
                foreach (var member in Visit(services, nested, name, partial, kind, true))
                    yield return member;
            }
            yield break;
        }

        foreach (var candidate in members)
        {
            if (candidate is not NamedTypeSymbol nested)
                continue;

            foreach (var member in Visit(services, nested, name, partial, kind, true))
                yield return member;
        }
    }

    private static bool Matches(Symbol member, ExtensionMemberKinds kind)
        => kind switch
        {
            ExtensionMemberKinds.InstanceMethods => member is MethodSymbol method && IsInstanceMethod(method),
            ExtensionMemberKinds.StaticMethods => member is MethodSymbol { IsStatic: true } method && method.IsStaticExtensionMember,
            ExtensionMemberKinds.InstanceProperties => member is PropertySymbol { IsExtensionProperty: true },
            ExtensionMemberKinds.StaticProperties => member is PropertySymbol { IsExtensionProperty: false, IsStatic: true } property &&
                property.GetExtensionReceiverType() is not null,
            _ => false
        };

    private static bool IsInstanceMethod(MethodSymbol method)
    {
        try
        {
            if (method.IsExtensionMethod)
                return true;

            var receiver = method.GetExtensionReceiverType();
            return receiver is not null && MethodParameterQueries.TryGetType(method, 0, out var parameter) &&
                SymbolEqualityComparer.Default.Equals(receiver, parameter);
        }
        catch (InvalidOperationException)
        {
            return false;
        }
    }
}
