using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class CompilationSymbolLookup
{
    private readonly ConcurrentDictionary<SourceExtensionContainerLookupKey, ImmutableArray<NamedTypeSymbol>> _sourceExtensionContainerCache = new();

    public ImmutableArray<NamedTypeSymbol> GetExtensionContainers(
        NamespaceSymbol namespaceSymbol,
        string? memberName,
        ExtensionMemberKinds kinds)
    {
        if (namespaceSymbol is null || kinds == ExtensionMemberKinds.None)
            return ImmutableArray<NamedTypeSymbol>.Empty;

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        if (!_compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed ||
            _compilation.SourceDeclarationsDeclared ||
            namespaceSymbol is not SourceNamespaceSymbol)
        {
            foreach (var container in GetSourceExtensionContainers(namespaceSymbol, memberName, kinds))
            {
                if (seen.Add(container.GetShallowLookupIdentityKey()))
                    builder.Add(container);
            }
        }

        if (!string.IsNullOrEmpty(memberName) &&
            kinds.HasFlag(ExtensionMemberKinds.InstanceMethods))
        {
            foreach (var metadataNamespace in GetMetadataNamespacesFor(namespaceSymbol).OfType<INamespaceExtensionLookup>())
            {
                foreach (var container in metadataNamespace.GetExtensionMethodContainers(memberName!))
                {
                    if (seen.Add(container.GetShallowLookupIdentityKey()))
                        builder.Add(container);
                }
            }
        }

        return builder.ToImmutable();
    }

    private ImmutableArray<NamedTypeSymbol> GetSourceExtensionContainers(
        NamespaceSymbol namespaceSymbol,
        string? memberName,
        ExtensionMemberKinds kinds)
    {
        if (!_compilation.SourceDeclarationsDeclared)
            return GetSourceExtensionContainersUncached(namespaceSymbol, memberName, kinds);

        var key = new SourceExtensionContainerLookupKey(namespaceSymbol.GetShallowLookupIdentityKey(), memberName, kinds);
        return _sourceExtensionContainerCache.GetOrAdd(
            key,
            _ => GetSourceExtensionContainersUncached(namespaceSymbol, memberName, kinds));
    }

    private static ImmutableArray<NamedTypeSymbol> GetSourceExtensionContainersUncached(
        NamespaceSymbol namespaceSymbol,
        string? memberName,
        ExtensionMemberKinds kinds)
    {
        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        CollectSourceExtensionContainers(namespaceSymbol, memberName, kinds, builder);
        return builder.ToImmutable();
    }

    private static void CollectSourceExtensionContainers(
        NamespaceSymbol namespaceSymbol,
        string? memberName,
        ExtensionMemberKinds kinds,
        ImmutableArray<NamedTypeSymbol>.Builder builder)
    {
        foreach (var member in namespaceSymbol.GetMembers())
        {
            switch (member)
            {
                case SourceNamedTypeSymbol sourceType
                    when SourceExtensionContainerHasRequestedMember(sourceType, memberName, kinds):
                    builder.Add(sourceType);
                    CollectSourceExtensionContainers(sourceType, memberName, kinds, builder);
                    break;

                case SourceNamedTypeSymbol sourceType:
                    CollectSourceExtensionContainers(sourceType, memberName, kinds, builder);
                    break;

                    // Extension scopes are namespace-specific. A namespace import makes
                    // extension containers declared in that namespace available, but it
                    // does not import extension containers from nested namespaces.
            }
        }
    }

    private static void CollectSourceExtensionContainers(
        SourceNamedTypeSymbol sourceType,
        string? memberName,
        ExtensionMemberKinds kinds,
        ImmutableArray<NamedTypeSymbol>.Builder builder)
    {
        var members = string.IsNullOrEmpty(memberName)
            ? sourceType.GetDeclaredMembersWithoutEnsuring()
            : sourceType.GetDeclaredMembersWithoutEnsuring(memberName!);

        foreach (var nested in members.OfType<SourceNamedTypeSymbol>())
        {
            if (SourceExtensionContainerHasRequestedMember(nested, memberName, kinds))
                builder.Add(nested);

            CollectSourceExtensionContainers(nested, memberName, kinds, builder);
        }
    }

    private static bool SourceExtensionContainerHasRequestedMember(
        SourceNamedTypeSymbol sourceType,
        string? memberName,
        ExtensionMemberKinds kinds)
    {
        var members = string.IsNullOrEmpty(memberName)
            ? sourceType.GetDeclaredMembersWithoutEnsuring()
            : sourceType.GetDeclaredMembersWithoutEnsuring(memberName!);

        foreach (var member in members)
        {
            if (member is MethodSymbol method)
            {
                if (kinds.HasFlag(ExtensionMemberKinds.InstanceMethods) && method.IsInstanceExtensionMember)
                    return true;

                if (kinds.HasFlag(ExtensionMemberKinds.StaticMethods) && method.IsStaticExtensionMember)
                    return true;
            }

            if (member is PropertySymbol property)
            {
                if (kinds.HasFlag(ExtensionMemberKinds.InstanceProperties) && property.IsExtensionProperty)
                    return true;

                if (kinds.HasFlag(ExtensionMemberKinds.StaticProperties) && property.IsStaticExtensionMember)
                    return true;
            }
        }

        return false;
    }

    private readonly record struct SourceExtensionContainerLookupKey(
        string NamespaceIdentity,
        string? MemberName,
        ExtensionMemberKinds Kinds);
}
