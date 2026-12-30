using System.Collections.Concurrent;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface CompilationLookupServices
{
    void EnsureSetup();
    NamespaceSymbol GlobalNamespace { get; }
    SourceNamespaceSymbol? SourceGlobalNamespace { get; }
    ImmutableArray<AssemblySymbol> ReferencedAssemblySymbols { get; }
    bool SourceDeclarationsDeclared { get; }
    bool IsSourceNamespaceLookupDeclarationCompletionSuppressed { get; }
    void DeclareIndexedSourceNamespace(NamespaceSymbol? parent, string name);
    NamedTypeSymbol? DeclareIndexedSourceType(NamespaceSymbol? parent, string name);
    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);
    NamedTypeSymbol? TryGetMetadataReferenceTypeByMetadataName(string metadataName);
}

internal sealed partial class CompilationSymbolLookup(CompilationLookupServices compilation)
{
    private readonly CompilationLookupServices _compilation = compilation;
    private readonly ConcurrentDictionary<string, NamespaceSymbol?> _namespaceCache = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<string, TypeSymbol?> _importedNamespaceTypes = new(StringComparer.Ordinal);
    private readonly ConcurrentDictionary<SimpleNamedTypeLookupKey, NamedTypeSymbol?> _simpleNamedTypeCache = new();

    public NamespaceSymbol? GetNamespace(string? metadataName)
    {
        _compilation.EnsureSetup();

        if (string.IsNullOrEmpty(metadataName))
            return _compilation.GlobalNamespace;

        if (_namespaceCache.TryGetValue(metadataName, out var cached))
            return cached;

        // Even a successful metadata lookup can be superseded by a source declaration.
        var cacheable = _compilation.SourceDeclarationsDeclared;
        var resolved = GetNamespaceUncached(metadataName);
        if (cacheable)
            _namespaceCache.TryAdd(metadataName, resolved);
        return resolved;
    }

    public IEnumerable<NamespaceSymbol> EnumerateGlobalNamespaceRoots()
    {
        if (_compilation.SourceGlobalNamespace is { } source)
            yield return source;

        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
            yield return assembly.GlobalNamespace;
    }

    public ImmutableArray<Symbol> GetGlobalMembers(string name)
        => string.IsNullOrEmpty(name) ? ImmutableArray<Symbol>.Empty : CollectGlobalMembers(name, false);

    public ImmutableArray<Symbol> GetGlobalMembersSourceFirst(string name)
        => string.IsNullOrEmpty(name) ? ImmutableArray<Symbol>.Empty : CollectGlobalMembers(name, true);

    public ImmutableArray<Symbol> GetGlobalMembers() => CollectGlobalMembers(null, false);

    private ImmutableArray<Symbol> CollectGlobalMembers(string? name, bool sourceFirst)
    {
        var source = _compilation.SourceGlobalNamespace;
        var sourceMembers = source is null ? ImmutableArray<Symbol>.Empty :
            name is null ? source.GetMembers() : source.GetMembers(name);
        if (sourceFirst && !sourceMembers.IsDefaultOrEmpty)
            return sourceMembers;

        var builder = ImmutableArray.CreateBuilder<Symbol>();
        var seen = new HashSet<string>(StringComparer.Ordinal);
        AddMembers(sourceMembers, builder, seen);
        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            var root = assembly.GlobalNamespace;
            AddMembers(name is null ? root.GetMembers() : root.GetMembers(name), builder, seen);
        }
        return builder.ToImmutable();
    }

    private static void AddMembers(ImmutableArray<Symbol> members, ImmutableArray<Symbol>.Builder builder, HashSet<string> seen)
    {
        foreach (var member in members)
        {
            if (seen.Add(member.GetShallowLookupIdentityKey()))
                builder.Add(member);
        }
    }

    public IEnumerable<NamedTypeSymbol> GetAllGlobalTypes()
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);

        foreach (var root in EnumerateGlobalNamespaceRoots())
        {
            foreach (var type in root.GetAllTypesRecursive())
            {
                if (seen.Add(type.GetShallowLookupIdentityKey()))
                    yield return type;
            }
        }
    }

    public IEnumerable<NamedTypeSymbol> GetExtensionConversionContainers()
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);

        if (_compilation.SourceGlobalNamespace is { } sourceGlobalNamespace)
        {
            foreach (var type in sourceGlobalNamespace.GetAllTypesRecursive())
            {
                if (type.HasStaticExtensionMembers &&
                    seen.Add(type.GetShallowLookupIdentityKey()))
                {
                    yield return type;
                }
            }
        }

        foreach (var assembly in _compilation.ReferencedAssemblySymbols.OfType<ImportedAssemblySymbol>())
        {
            foreach (var type in assembly.GetExtensionConversionContainers())
            {
                if (seen.Add(type.GetShallowLookupIdentityKey()))
                    yield return type;
            }
        }
    }

    public NamespaceSymbol? LookupNamespaceSourceFirst(NamespaceSymbol? currentNamespace, string name, bool includeGlobalFallback = true)
    {
        if (string.IsNullOrEmpty(name))
            return null;

        if (_compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed || !includeGlobalFallback)
        {
            _compilation.DeclareIndexedSourceNamespace(currentNamespace, name);
            if (includeGlobalFallback && currentNamespace is not null)
                _compilation.DeclareIndexedSourceNamespace(null, name);
        }

        var candidates = ImmutableArray.CreateBuilder<NamespaceSymbol>();

        var sourceCurrent = currentNamespace is SourceNamespaceSymbol sourceNamespace
            ? sourceNamespace.LookupNamespace(name)
            : null;
        if (sourceCurrent is not null)
            candidates.Add(sourceCurrent);

        if (currentNamespace is not null)
        {
            if (currentNamespace is SourceNamespaceSymbol)
            {
                foreach (var metadataNamespace in GetMetadataNamespacesFor(currentNamespace))
                {
                    if (metadataNamespace.LookupNamespace(name) is { } child)
                        candidates.Add(child);
                }
            }
            else if (currentNamespace.LookupNamespace(name) is { } metadataCurrent)
            {
                candidates.Add(metadataCurrent);
            }
        }

        if (MergeNamespaceCandidates(candidates) is { } scopedNamespace)
            return scopedNamespace;
        if (!includeGlobalFallback)
            return null;

        var sourceGlobal = _compilation.SourceGlobalNamespace?.LookupNamespace(name);
        if (sourceGlobal is not null)
            candidates.Add(sourceGlobal);

        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            if (assembly.GlobalNamespace.LookupNamespace(name) is { } metadataNamespace)
                candidates.Add(metadataNamespace);
        }

        return MergeNamespaceCandidates(candidates);
    }

    public TypeSymbol? LookupTypeSourceFirst(NamespaceSymbol? currentNamespace, string name, bool includeGlobalFallback = true)
    {
        if (string.IsNullOrEmpty(name))
            return null;

        if ((_compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed || !includeGlobalFallback) &&
            _compilation.DeclareIndexedSourceType(currentNamespace, name) is { } indexedSourceType)
        {
            return indexedSourceType;
        }

        var sourceType = currentNamespace is SourceNamespaceSymbol sourceNamespace
            ? sourceNamespace.LookupTypeDeclared(name)
            : null;
        if (sourceType is not null)
            return sourceType;

        if (currentNamespace is SourceNamespaceSymbol)
        {
            foreach (var metadataNamespace in GetMetadataNamespacesFor(currentNamespace))
                if (metadataNamespace.LookupType(name) is { } siblingType)
                    return CanonicalMetadataType(siblingType);
        }

        if (currentNamespace is not SourceNamespaceSymbol and not null &&
            currentNamespace.LookupType(name) is { } metadataOrMergedType)
        {
            return CanonicalMetadataType(metadataOrMergedType);
        }

        // The source global namespace already searched every metadata root above.
        if (!includeGlobalFallback || currentNamespace is SourceNamespaceSymbol { IsGlobalNamespace: true } &&
            ReferenceEquals(currentNamespace, _compilation.SourceGlobalNamespace))
            return null;

        sourceType = _compilation.SourceGlobalNamespace?.LookupTypeDeclared(name);
        if (sourceType is not null)
            return sourceType;

        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            if (assembly.GlobalNamespace.LookupType(name) is { } metadataType)
                return CanonicalMetadataType(metadataType);
        }

        return null;

        // Namespace enumeration can expose duplicate bridge/facade declarations in
        // a different order than metadata-name lookup. Use the same canonical
        // selection as ImportBinder, while preserving explicitly declared source types.
        TypeSymbol CanonicalMetadataType(TypeSymbol type) => type is NamedTypeSymbol named
            ? _compilation.GetTypeByMetadataName(named.ToFullyQualifiedMetadataName()) ?? type
            : type;
    }

    public NamedTypeSymbol? GetTypeByMetadataNameSourceFirst(string metadataName)
    {
        if (string.IsNullOrEmpty(metadataName))
            return null;

        return _compilation.GetTypeByMetadataName(metadataName);
    }

    public NamedTypeSymbol? GetTypeByMetadataNameMetadataOnly(string metadataName)
    {
        if (string.IsNullOrEmpty(metadataName))
            return null;

        return _compilation.TryGetMetadataReferenceTypeByMetadataName(metadataName);
    }

    internal TypeSymbol? GetImportedNamespaceType(string name)
    {
        // A namespace import can also denote a static receiver. Early lookups
        // can miss source declarations and suppressed lookups use metadata only.
        var suppressed = _compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed;
        var cacheable = !suppressed && _compilation.SourceDeclarationsDeclared;
        if (cacheable && _importedNamespaceTypes.TryGetValue(name, out var cached))
            return cached;

        TypeSymbol? type = suppressed
            ? GetTypeByMetadataNameMetadataOnly(name)
            : GetTypeByMetadataNameSourceFirst(name);
        type ??= ResolveContainingType(name, suppressed);
        if (cacheable)
            _importedNamespaceTypes.TryAdd(name, type);
        return type;
    }

    private TypeSymbol? ResolveContainingType(string name, bool suppressed)
    {
        var lastDot = name.LastIndexOf('.');
        if (lastDot <= 0 || lastDot == name.Length - 1)
            return null;

        var ns = GetNamespace(name[..lastDot]);
        var typeName = name[(lastDot + 1)..];
        if (!suppressed && LookupTypeSourceFirst(ns, typeName) is { } found)
            return found;
        if (ns is not null)
            foreach (var member in ns.GetMembers(typeName))
                if (member is TypeSymbol type)
                    return type;
        return null;
    }

    public NamedTypeSymbol? GetTypeBySimpleName(string name, int arity)
    {
        if (string.IsNullOrEmpty(name))
            return null;

        var key = new SimpleNamedTypeLookupKey(name, arity);
        if (_simpleNamedTypeCache.TryGetValue(key, out var cached))
            return cached;

        var cacheable = _compilation.SourceDeclarationsDeclared;
        var resolved = GetTypeBySimpleNameUncached(name, arity);
        if (cacheable)
            _simpleNamedTypeCache.TryAdd(key, resolved);
        return resolved;
    }

    private NamedTypeSymbol? GetTypeBySimpleNameUncached(string name, int arity)
    {
        if (_compilation.SourceGlobalNamespace is { } source)
        {
            foreach (var type in source.GetAllTypesRecursive())
            {
                if (type.Name == name && (type.Arity == arity || type.TypeParameters.Length == arity))
                    return type;
            }
        }

        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            if (assembly is ImportedAssemblySymbol imported && imported.GetTypeBySimpleName(name, arity) is { } type)
                return type;
        }

        return null;
    }

    private IEnumerable<NamespaceSymbol> GetMetadataNamespacesFor(NamespaceSymbol namespaceSymbol)
    {
        if (namespaceSymbol is INamespaceExtensionLookup)
        {
            yield return namespaceSymbol;
            yield break;
        }

        var metadataName = namespaceSymbol.MetadataName;
        if (string.IsNullOrEmpty(metadataName))
        {
            foreach (var assembly in _compilation.ReferencedAssemblySymbols)
                yield return assembly.GlobalNamespace;

            yield break;
        }

        var parts = metadataName.Split('.', StringSplitOptions.RemoveEmptyEntries);
        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            if (TryResolve(assembly.GlobalNamespace, parts) is { } metadataNamespace)
                yield return metadataNamespace;
        }
    }

    private readonly record struct SimpleNamedTypeLookupKey(string Name, int Arity);

    private NamespaceSymbol? GetNamespaceUncached(string metadataName)
    {
        var namespaceParts = metadataName.Split('.', StringSplitOptions.RemoveEmptyEntries);
        if (namespaceParts.Length == 0)
            return _compilation.GlobalNamespace;

        var namespaces = ImmutableArray.CreateBuilder<NamespaceSymbol>();

        var source = TryResolve(_compilation.SourceGlobalNamespace, namespaceParts);
        if (source is not null)
            namespaces.Add(source);

        foreach (var assembly in _compilation.ReferencedAssemblySymbols)
        {
            var candidate = TryResolve(assembly.GlobalNamespace, namespaceParts);
            if (candidate is not null)
                namespaces.Add(candidate);
        }

        return MergeNamespaceCandidates(namespaces);
    }

    private static NamespaceSymbol? MergeNamespaceCandidates(ImmutableArray<NamespaceSymbol>.Builder namespaces)
    {
        if (namespaces.Count == 0)
            return null;
        if (namespaces.Count == 1)
            return namespaces[0];

        var unique = namespaces.Distinct().ToImmutableArray();

        return unique.Length == 1 ? unique[0] : new MergedNamespaceSymbol(unique, null);
    }

    private static NamespaceSymbol? TryResolve(NamespaceSymbol? root, string[] parts)
    {
        if (root is null)
            return null;

        var current = root;
        foreach (var part in parts)
        {
            current = current.LookupNamespace(part)
                ?? current.GetMembers(part)
                    .OfType<NamespaceSymbol>()
                    .FirstOrDefault();

            if (current is null)
                return null;
        }

        return current;
    }
}
