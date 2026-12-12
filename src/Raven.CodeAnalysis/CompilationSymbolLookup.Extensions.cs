using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed partial class CompilationSymbolLookup
{
    private readonly ConcurrentDictionary<SourceExtensionContainerLookupKey, ImmutableArray<NamedTypeSymbol>> _sourceExtensionContainerCache = new();

    public ImmutableArray<NamedTypeSymbol> GetExtensionContainers(
        NamespaceSymbol? namespaceSymbol,
        string? memberName,
        ExtensionMemberKinds kinds)
    {
        if (namespaceSymbol is null || kinds == ExtensionMemberKinds.None)
            return ImmutableArray<NamedTypeSymbol>.Empty;

        if (namespaceSymbol is AliasNamespaceSymbol { UnderlyingSymbol: NamespaceSymbol target })
            namespaceSymbol = target;

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        // Query source parts separately. A metadata index need not enumerate its namespace.
        if (!_compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed || _compilation.SourceDeclarationsDeclared)
        {
            if (namespaceSymbol is SourceNamespaceSymbol source)
                AddContainers(GetSourceExtensionContainers(source, memberName, kinds), builder, seen);
            else if (namespaceSymbol is MergedNamespaceSymbol merged)
            {
                foreach (var part in merged.GetMergedNamespaces())
                {
                    if (part is SourceNamespaceSymbol sourcePart)
                        AddContainers(GetSourceExtensionContainers(sourcePart, memberName, kinds), builder, seen);
                }
            }
        }

        if (!string.IsNullOrEmpty(memberName) && kinds.HasFlag(ExtensionMemberKinds.InstanceMethods))
        {
            foreach (var candidate in GetMetadataNamespacesFor(namespaceSymbol))
            {
                if (candidate is INamespaceExtensionLookup lookup)
                    AddContainers(lookup.GetExtensionMethodContainers(memberName), builder, seen);
            }
        }

        return builder.ToImmutable();
    }

    private static void AddContainers(ImmutableArray<NamedTypeSymbol> containers,
        ImmutableArray<NamedTypeSymbol>.Builder builder, HashSet<string> seen)
    {
        foreach (var container in containers)
        {
            if (seen.Add(container.GetShallowLookupIdentityKey()))
                builder.Add(container);
        }
    }

    private ImmutableArray<NamedTypeSymbol> GetSourceExtensionContainers(
        SourceNamespaceSymbol source, string? memberName, ExtensionMemberKinds kinds)
    {
        var cacheable = _compilation.SourceDeclarationsDeclared;
        var key = new SourceExtensionContainerLookupKey(source, memberName, kinds);
        if (cacheable && _sourceExtensionContainerCache.TryGetValue(key, out var cached))
            return cached;

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        // An import includes nested types, but does not open child namespaces.
        foreach (var member in source.GetMembers())
        {
            if (member is SourceNamedTypeSymbol type)
                CollectSourceExtensionContainers(type, memberName, kinds, builder);
        }

        var result = builder.ToImmutable();
        if (cacheable)
            _sourceExtensionContainerCache.TryAdd(key, result);
        return result;
    }

    private static void CollectSourceExtensionContainers(
        SourceNamedTypeSymbol type, string? memberName, ExtensionMemberKinds kinds,
        ImmutableArray<NamedTypeSymbol>.Builder builder)
    {
        // Filter members by name, never the types that may contain them.
        var members = type.GetDeclaredMembersWithoutEnsuring();
        foreach (var member in members)
        {
            if (!string.IsNullOrEmpty(memberName) && member.Name != memberName)
                continue;
            if (MatchesExtensionKind(member, kinds))
            {
                builder.Add(type);
                break;
            }
        }

        foreach (var member in members)
        {
            if (member is SourceNamedTypeSymbol nested)
                CollectSourceExtensionContainers(nested, memberName, kinds, builder);
        }
    }

    private static bool MatchesExtensionKind(Symbol member, ExtensionMemberKinds kinds)
    {
        if (member is MethodSymbol method &&
            (kinds & (ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.StaticMethods)) != 0)
        {
            return method.ExtensionMemberKind switch
            {
                ExtensionMemberKind.Instance => kinds.HasFlag(ExtensionMemberKinds.InstanceMethods),
                ExtensionMemberKind.Static => kinds.HasFlag(ExtensionMemberKinds.StaticMethods),
                _ => false
            };
        }

        if (member is PropertySymbol property &&
            (kinds & (ExtensionMemberKinds.InstanceProperties | ExtensionMemberKinds.StaticProperties)) != 0)
        {
            if (property.IsExtensionProperty && kinds.HasFlag(ExtensionMemberKinds.InstanceProperties))
                return true;

            return property.ExtensionMemberKind switch
            {
                ExtensionMemberKind.Instance => kinds.HasFlag(ExtensionMemberKinds.InstanceProperties),
                ExtensionMemberKind.Static => kinds.HasFlag(ExtensionMemberKinds.StaticProperties),
                _ => false
            };
        }

        return false;
    }

    private readonly record struct SourceExtensionContainerLookupKey(
        SourceNamespaceSymbol Namespace,
        string? MemberName,
        ExtensionMemberKinds Kinds);
}
