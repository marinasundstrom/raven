using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.Reflection;
using System.Threading;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEModuleSymbol : PESymbol, ModuleSymbol, ReflectionNamespaceModule
{
    private sealed class LookupTables
    {
        internal readonly ConcurrentDictionary<Type, TypeSymbol> TypeSymbolTypeInfoMapping = new();
        internal readonly ConcurrentDictionary<(string AssemblyName, string MetadataName), NamedTypeSymbol?> MetadataIdentityTypeMapping = new();
        internal readonly ConcurrentDictionary<string, NamedTypeSymbol> ResolvedMetadataTypes = new(StringComparer.Ordinal);
        internal readonly ConcurrentDictionary<string, NamespaceSymbol> NamespaceSymbolByMetadataName = new(StringComparer.Ordinal);
    }

    private LookupTables? _tables;

    private LookupTables Tables => LazyInitializer.EnsureInitialized(ref _tables);

    private readonly object _typeCreationGate = new();
    private readonly ReflectionModuleTypeProvider _reflectionTypeLoader;
    private readonly PEAssemblySymbol _assembly;
    private readonly Module _module;
    private NamespaceSymbol? _globalNamespace;
    private readonly object _globalNamespaceGate = new();

    public PEModuleSymbol(
        ReflectionModuleTypeProvider reflectionTypeLoader,
        PEAssemblySymbol assembly,
        Module module,
        Location[] locations,
        ImmutableArray<AssemblySymbol> referencedAssemblySymbols)
        : base(assembly, null, null, locations)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _assembly = assembly;
        _module = module;
        ReferencedAssemblySymbols = referencedAssemblySymbols;
    }

    public override SymbolKind Kind => SymbolKind.Module;

    public override string Name => string.IsNullOrEmpty(_module.Name) ? _module.ScopeName : _module.Name;

    public override AssemblySymbol ContainingAssembly => _assembly;

    public NamespaceSymbol GlobalNamespace
    {
        get
        {
            if (_globalNamespace is not null)
                return _globalNamespace;

            lock (_globalNamespaceGate)
            {
                _globalNamespace ??= new PENamespaceSymbol(_reflectionTypeLoader, this, string.Empty, this, null);
                return _globalNamespace;
            }
        }
    }

    public ImmutableArray<AssemblySymbol> ReferencedAssemblySymbols { get; }

    public NamespaceSymbol? GetModuleNamespace(NamespaceSymbol namespaceSymbol) =>
        ModuleNamespaceResolver.Resolve(this, namespaceSymbol);

    public TypeSymbol? GetType(Type type)
    {
        // A constructed type is a use of a declaration. Registering it as a
        // definition would add a second member to its namespace or declaring type.
        if (type.IsPointer || type.IsByRef || type.IsConstructedGenericType)
            return _reflectionTypeLoader.ResolveType(type);

        if (Tables.TypeSymbolTypeInfoMapping.TryGetValue(type, out var typeSymbol))
            return typeSymbol;

        var metadataIdentity = BuildMetadataIdentity(type);
        if (Tables.MetadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var metadataType) && metadataType is not null)
            return metadataType;

        // If the runtime type belongs to this module's assembly, we can intern it directly.
        // MetadataLoadContext can hand us equivalent assembly identities through distinct
        // Assembly instances when packages mix ref assets and dependency references.
        // Avoid walking namespaces/members first, as that can create alternate symbol instances.
        var thisAssembly = PEContainingAssembly.GetAssemblyInfo();
        if (ReferenceEquals(type.Assembly, thisAssembly) ||
            AssemblyIdentityMatches(type.Assembly.GetName(), thisAssembly.GetName()))
        {
            return GetOrCreateTypeSymbol(type);
        }

        // Otherwise, ask referenced assemblies. Package reference assets can arrive as sibling
        // metadata references even when MetadataLoadContext could not wire them into this
        // module's direct reference set, so fall back to the compilation-wide references too.
        return ResolveFromAssemblySymbols(ReferencedAssemblySymbols, type)
            ?? ResolveFromAssemblySymbols(_reflectionTypeLoader.ReferencedAssemblySymbols, type);
    }

    private static TypeSymbol? ResolveFromAssemblySymbols(IEnumerable<AssemblySymbol> assemblySymbols, Type type)
    {
        var typeAssemblyName = type.Assembly.GetName();
        var metadataIdentity = BuildMetadataIdentity(type);

        foreach (var assemblySymbol in assemblySymbols.OfType<PEAssemblySymbol>())
        {
            var assembly = assemblySymbol.GetAssemblyInfo();
            if (!AssemblyIdentityMatches(typeAssemblyName, assembly.GetName()))
                continue;

            if (assemblySymbol.GetTypeByMetadataName(type.FullName ?? type.Name) is { } namedType)
                return namedType;

            if (assemblySymbol.PrimaryModule.Tables.MetadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var cached) && cached is not null)
                return cached;

            return assemblySymbol.GetType(type);
        }

        return null;
    }

    private static bool AssemblyIdentityMatches(AssemblyName left, AssemblyName right)
    {
        if (!string.Equals(left.Name, right.Name, StringComparison.OrdinalIgnoreCase))
            return false;

        if (left.Version is not null &&
            right.Version is not null &&
            left.Version != right.Version)
        {
            return false;
        }

        if (!string.Equals(left.CultureName ?? string.Empty, right.CultureName ?? string.Empty, StringComparison.OrdinalIgnoreCase))
            return false;

        return PublicKeyTokensEqual(left.GetPublicKeyToken(), right.GetPublicKeyToken());
    }

    private static bool PublicKeyTokensEqual(byte[]? left, byte[]? right)
        => (left ?? []).AsSpan().SequenceEqual(right ?? []);

    // Metadata type names never contain generic argument lists ("<...>") or commas.
    // Commas are interpreted by the runtime as assembly-qualified name separators.
    // Examples of problematic display names: "System.Result<(), CustomError>.Ok".
    private static bool LooksLikeNonMetadataTypeName(string name)
    {
        return name.IndexOf('<') >= 0 || name.IndexOf('>') >= 0 || name.IndexOf(',') >= 0;
    }

    public Symbol? ResolveMetadataMember(NamespaceSymbol namespaceSymbol, string name)
    {
        if (string.IsNullOrEmpty(name))
            return null;

        // This API only supports metadata names (no type arguments). If a display-form name
        // slips through (e.g. contains "<" or ","), do not forward it to reflection.
        if (LooksLikeNonMetadataTypeName(name))
            return null;

        var nsName = namespaceSymbol.ToMetadataName();
        var fullName = string.IsNullOrEmpty(nsName) ? name : nsName + "." + name;

        if (Tables.ResolvedMetadataTypes.TryGetValue(fullName, out var cached))
            return cached;

        var assembly = PEContainingAssembly.GetAssemblyInfo();

        var value = ResolveTypeFromAssembly(fullName, assembly);
        if (value is not null)
        {
            if (value is NamedTypeSymbol named)
                Tables.ResolvedMetadataTypes.TryAdd(fullName, named);

            return value;
        }

        if (MetadataNamespaceExists(fullName) && namespaceSymbol is NamespaceSymbol parentNs)
        {
            // Check if the namespace already exists in the parent
            if (parentNs.IsMemberDefined(name, out var existingSymbol))
                return existingSymbol;

            return GetOrCreateNamespaceSymbol(fullName);
        }

        return null;
    }

    private Symbol? ResolveTypeFromAssembly(string fullName, Assembly assembly)
    {
        // If a display-form name slips through, `Assembly.GetType` (under MetadataLoadContext)
        // may interpret the comma in generic argument lists as an assembly separator and throw.
        if (LooksLikeNonMetadataTypeName(fullName))
            return null;

        var metadataIdentity = BuildMetadataIdentity(assembly, fullName);
        if (Tables.MetadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var cached))
            return cached;

        var type = assembly.GetType(fullName, throwOnError: false, ignoreCase: false);
        if (type is not null)
            return GetType(type);

        // Cache only reflection misses. A later concrete type registration replaces null.
        if (!assembly.IsDynamic)
            Tables.MetadataIdentityTypeMapping.TryAdd(metadataIdentity, null);

        return null;
    }

    public ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName)
        => _assembly.MetadataState.GetTopLevelTypes(namespaceMetadataName);

    public ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName, string name)
        => _assembly.MetadataState.GetTopLevelTypes(namespaceMetadataName, name);

    public bool MetadataNamespaceExists(string metadataName)
        => _assembly.MetadataState.NamespaceExists(metadataName);

    public ImmutableArray<string> GetDirectNestedNamespaceNames(string namespaceMetadataName)
        => _assembly.MetadataState.GetDirectNestedNamespaceNames(namespaceMetadataName);

    public ImmutableArray<Type> GetExtensionMethodContainersInNamespace(string namespaceMetadataName, string methodName)
        => PEMetadataAssemblyState.GetExtensionMethodContainers(_assembly.GetAssemblyInfo(), namespaceMetadataName, methodName);

    private TypeSymbol GetOrCreateTypeSymbol(Type type)
    {
        if (Tables.TypeSymbolTypeInfoMapping.TryGetValue(type, out var existing))
            return existing;

        // Nested types must be created under their declaring type, not under the namespace.
        if (type.IsNested && type.DeclaringType is not null)
        {
            var declaring = GetType(type.DeclaringType) as NamedTypeSymbol;
            if (declaring is null)
            {
                // Fallback: attempt direct creation; will still be cached by Type.
                return CreateMetadataTypeSymbol(type);
            }

            // Ensure the declaring type has had a chance to load its members so the nested container is stable.
            _ = declaring.GetMembers();

            var containingNamespace = declaring.ContainingNamespace ?? GlobalNamespace;
            return CreateMetadataTypeSymbol(type.GetTypeInfo(), containingNamespace, declaring, declaring);
        }

        // Top-level type: create under its namespace.
        return CreateMetadataTypeSymbol(type);
    }

    private PENamedTypeSymbol CreateMetadataTypeSymbol(Type type)
    {
        var ns = GetOrCreateNamespaceSymbol(type.Namespace);
        return CreateMetadataTypeSymbol(type.GetTypeInfo(), ns, containingType: null, containingSymbol: ns);
    }

    internal PENamedTypeSymbol CreateMetadataTypeSymbol(
        System.Reflection.TypeInfo typeInfo,
        NamespaceSymbol containingNamespace,
        NamedTypeSymbol? containingType,
        Symbol containingSymbol)
    {
        var runtimeType = typeInfo.AsType();
        if (Tables.TypeSymbolTypeInfoMapping.TryGetValue(runtimeType, out var existingSymbol))
            return (PENamedTypeSymbol)existingSymbol;

        lock (_typeCreationGate)
        {
            if (Tables.TypeSymbolTypeInfoMapping.TryGetValue(runtimeType, out var cachedSymbol))
                return (PENamedTypeSymbol)cachedSymbol;

            PENamedTypeSymbol typeSymbol = typeInfo.IsArray
                ? new PEArrayTypeSymbol(_reflectionTypeLoader, typeInfo, containingSymbol, containingType, containingNamespace,
                    [new MetadataLocation(containingNamespace.ContainingModule!)])
                : PENamedTypeSymbol.Create(_reflectionTypeLoader, typeInfo, containingSymbol, containingType, containingNamespace,
                    [new MetadataLocation(containingNamespace.ContainingModule!)]);

            Tables.TypeSymbolTypeInfoMapping[runtimeType] = typeSymbol;
            Tables.MetadataIdentityTypeMapping[BuildMetadataIdentity(runtimeType)] = typeSymbol;

            return typeSymbol;
        }
    }

    private static (string AssemblyName, string MetadataName) BuildMetadataIdentity(Type type)
    {
        var metadataName = type.FullName ?? type.Name;
        return BuildMetadataIdentity(type.Assembly, metadataName);
    }

    private static (string AssemblyName, string MetadataName) BuildMetadataIdentity(Assembly assembly, string metadataName)
        => (assembly.FullName ?? assembly.GetName().FullName, metadataName);

    public NamespaceSymbol GetOrCreateNamespaceSymbol(string? ns)
    {
        if (string.IsNullOrEmpty(ns))
            return GlobalNamespace;

        lock (_globalNamespaceGate)
        {
            var parts = ns.Split('.');
            var current = (NamespaceSymbol)GlobalNamespace;
            var namespaces = Tables.NamespaceSymbolByMetadataName;
            var prefix = string.Empty;

            foreach (var part in parts)
            {
                prefix = string.IsNullOrEmpty(prefix) ? part : $"{prefix}.{part}";
                if (namespaces.TryGetValue(prefix, out var cached))
                {
                    current = cached;
                    continue;
                }

                var next = new PENamespaceSymbol(_reflectionTypeLoader, this, part, current, current);

                namespaces.TryAdd(prefix, next);
                current = next;
            }

            return current;
        }
    }

}
