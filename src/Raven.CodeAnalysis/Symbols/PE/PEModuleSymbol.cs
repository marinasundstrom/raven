using System.Collections.Concurrent;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEModuleSymbol : PESymbol, ModuleSymbol, ReflectionModuleSymbol
{
    readonly ConcurrentDictionary<Type, TypeSymbol> _typeSymbolTypeInfoMapping = new();
    readonly ConcurrentDictionary<string, NamedTypeSymbol> _metadataIdentityTypeMapping = new(StringComparer.Ordinal);
    readonly ConcurrentDictionary<string, NamedTypeSymbol> _resolvedMetadataTypes = new(StringComparer.Ordinal);
    readonly ConcurrentDictionary<string, NamespaceSymbol> _namespaceSymbolByMetadataName = new(StringComparer.Ordinal);
    private readonly object _typeCreationGate = new();
    private readonly ReflectionTypeLoader _reflectionTypeLoader;
    private readonly PEAssemblySymbol _assembly;
    private readonly Module _module;
    private NamespaceSymbol? _globalNamespace;
    private readonly object _globalNamespaceGate = new();

    public PEModuleSymbol(
        ReflectionTypeLoader reflectionTypeLoader,
        PEAssemblySymbol assembly,
        Module module,
        Location[] locations,
        IEnumerable<AssemblySymbol> referencedAssemblySymbols)
        : base(assembly, null, null, locations)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _assembly = assembly;
        _module = module;
        ReferencedAssemblySymbols = referencedAssemblySymbols.ToImmutableArray();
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
                _namespaceSymbolByMetadataName.TryAdd(string.Empty, _globalNamespace);
                return _globalNamespace;
            }
        }
    }

    public ImmutableArray<AssemblySymbol> ReferencedAssemblySymbols { get; }

    public NamespaceSymbol? GetModuleNamespace(NamespaceSymbol namespaceSymbol) =>
        ModuleNamespaceResolver.Resolve(this, namespaceSymbol);

    public TypeSymbol? GetType(Type type)
    {
        if (type.IsPointer || type.IsByRef)
            return _reflectionTypeLoader.ResolveType(type);

        if (_typeSymbolTypeInfoMapping.TryGetValue(type, out var typeSymbol))
            return typeSymbol;

        var metadataIdentity = BuildMetadataIdentity(type);
        if (_metadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var metadataType))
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
            ?? ResolveFromAssemblySymbols(_reflectionTypeLoader.Compilation.ReferencedAssemblySymbols, type);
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

            if (assemblySymbol.PrimaryModule._metadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var cached))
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
    {
        left ??= [];
        right ??= [];

        if (left.Length != right.Length)
            return false;

        for (var i = 0; i < left.Length; i++)
        {
            if (left[i] != right[i])
                return false;
        }

        return true;
    }

    private TypeSymbol? FindType(NamespaceSymbol namespaceSymbol, Type type)
    {
        if (type.IsNested)
        {
            // Nested types are not namespace members; they are members of their declaring type.
            return GetOrCreateTypeSymbol(type);
        }

        var parts = (type.FullName ?? type.Name).Split('.'); // "System.Collections.Generic.List`1" → [System, Collections, Generic, List`1]
        int index = 0;
        NamespaceSymbol currentNamespace = namespaceSymbol;

        // Walk namespaces
        while (index < parts.Length - 1)
        {
            var nsPart = parts[index++];
            var nextNamespace = currentNamespace.GetMembers(nsPart)
                .OfType<NamespaceSymbol>()
                .FirstOrDefault();
            if (nextNamespace is null)
                return null;

            currentNamespace = nextNamespace;
        }

        // Final part is the type name
        var typeName = parts[^1];

        var t = currentNamespace.GetMembers(typeName)
                               .OfType<PENamedTypeSymbol>()
                               .Where(x => string.Equals(
                                   BuildMetadataIdentity(x.GetTypeInfo().AsType()),
                                   BuildMetadataIdentity(type),
                                   StringComparison.Ordinal))
                               .FirstOrDefault();

        if (t is not null) return t;

        return ResolveMetadataMember(GlobalNamespace, type.FullName ?? type.Name) as TypeSymbol;
    }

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

        if (_resolvedMetadataTypes.TryGetValue(fullName, out var cached))
            return cached;

        var assembly = PEContainingAssembly.GetAssemblyInfo();

        var value = ResolveTypeFromAssembly(fullName, assembly);
        if (value is not null)
        {
            if (value is NamedTypeSymbol named)
                _resolvedMetadataTypes.TryAdd(fullName, named);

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
        if (_metadataIdentityTypeMapping.TryGetValue(metadataIdentity, out var cached))
            return cached;

        var type = assembly.GetType(fullName, throwOnError: false, ignoreCase: false);
        if (type is not null)
        {
            return GetType(type);
        }

        return null;
    }

    internal ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName)
        => _assembly.MetadataState.GetTopLevelTypes(namespaceMetadataName);

    internal ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName, string name)
        => _assembly.MetadataState.GetTopLevelTypes(namespaceMetadataName, name);

    internal bool MetadataNamespaceExists(string metadataName)
        => _assembly.MetadataState.NamespaceExists(metadataName);

    internal ImmutableArray<string> GetDirectNestedNamespaceNames(string namespaceMetadataName)
        => _assembly.MetadataState.GetDirectNestedNamespaceNames(namespaceMetadataName);

    internal ImmutableArray<Type> GetExtensionMethodContainersInNamespace(string namespaceMetadataName, string methodName)
        => PEMetadataAssemblyState.GetExtensionMethodContainers(_assembly.GetAssemblyInfo(), namespaceMetadataName, methodName);

    /*
        private TypeSymbol GetOrCreateTypeSymbol(Type type)
        {
            if (_typeSymbolTypeInfoMapping.TryGetValue(type, out var existing))
                return existing;

            // Nested types must be created under their declaring type, not under the namespace.
            if (type.IsNested && type.DeclaringType is not null)
            {
                var declaring = GetType(type.DeclaringType) as NamedTypeSymbol;
                if (declaring is null)
                    return compilation.GetTypeByMetadataName(type.FullName ?? type.Name) ?? compilation.ErrorTypeSymbol;

                // Ensure the declaring type has had a chance to load its members so the nested container is stable.
                _ = declaring.GetMembers();

                var containingNamespace = declaring.ContainingNamespace;
                return CreateMetadataTypeSymbol(type.GetTypeInfo(), containingNamespace, declaring, declaring);
            }

            // Top-level type: create under its namespace.
            var ns = GetOrCreateNamespaceSymbol(type.Namespace);
            return CreateMetadataTypeSymbol(type.GetTypeInfo(), ns, containingType: null, containingSymbol: ns);
        }
        */

    private TypeSymbol GetOrCreateTypeSymbol(Type type)
    {
        if (_typeSymbolTypeInfoMapping.TryGetValue(type, out var existing))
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
        if (_typeSymbolTypeInfoMapping.TryGetValue(typeInfo.AsType(), out var existingSymbol))
            return (PENamedTypeSymbol)existingSymbol;

        lock (_typeCreationGate)
        {
            if (_typeSymbolTypeInfoMapping.TryGetValue(typeInfo.AsType(), out existingSymbol))
                return (PENamedTypeSymbol)existingSymbol;

            PENamedTypeSymbol typeSymbol;

            if (typeInfo.IsArray)
            {
                typeSymbol = new PEArrayTypeSymbol(
                    _reflectionTypeLoader,
                    typeInfo, containingSymbol, containingType, containingNamespace,
                    [new MetadataLocation(containingNamespace.ContainingModule!)]);
            }
            else
            {
                typeSymbol = PENamedTypeSymbol.Create(
                    _reflectionTypeLoader,
                    typeInfo,
                    containingSymbol,
                    containingType,
                    containingNamespace,
                    [new MetadataLocation(containingNamespace.ContainingModule!)]);
            }

            _typeSymbolTypeInfoMapping[typeInfo.AsType()] = typeSymbol;
            _metadataIdentityTypeMapping[BuildMetadataIdentity(typeInfo.AsType())] = typeSymbol;

            return typeSymbol;
        }
    }

    private static string BuildMetadataIdentity(Type type)
    {
        var metadataName = type.FullName ?? type.Name;
        return BuildMetadataIdentity(type.Assembly, metadataName);
    }

    private static string BuildMetadataIdentity(Assembly assembly, string metadataName)
    {
        var assemblyName = assembly.GetName().Name ?? string.Empty;
        return $"{assemblyName}:{metadataName}";
    }

    internal NamespaceSymbol GetOrCreateNamespaceSymbol(string? ns)
    {
        if (string.IsNullOrEmpty(ns))
            return GlobalNamespace;

        lock (_globalNamespaceGate)
        {
            var parts = ns.Split('.');
            var current = (NamespaceSymbol)GlobalNamespace;
            var prefix = string.Empty;

            foreach (var part in parts)
            {
                prefix = string.IsNullOrEmpty(prefix) ? part : $"{prefix}.{part}";
                if (_namespaceSymbolByMetadataName.TryGetValue(prefix, out var cached))
                {
                    current = cached;
                    continue;
                }

                var next = new PENamespaceSymbol(_reflectionTypeLoader, this, part, current, current);

                _namespaceSymbolByMetadataName.TryAdd(prefix, next);
                current = next;
            }

            return current;
        }
    }

}
