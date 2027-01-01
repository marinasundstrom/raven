using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;

using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal sealed partial class PENamespaceSymbol : PESymbol, NamespaceSymbol, INamespaceExtensionLookup, SymbolMemberContainer
{
    internal override string DocumentationMemberId => IsGlobalNamespace ? string.Empty : "N:" + this.ToMetadataName();

    private readonly ReflectionNamespaceTypeProvider _reflectionTypeLoader;
    private readonly ReflectionNamespaceModule? _module;
    private readonly List<Symbol> _members = new();
    private Dictionary<string, List<Symbol>>? _byName;
    private readonly object _membersGate = new();
    private readonly Dictionary<string, string> _loadedNames = new(StringComparer.Ordinal);
    private readonly HashSet<string> _memberNamesLoading = new(StringComparer.Ordinal);
    private readonly string _name;
    private readonly string _metadataName;
    private bool _membersLoading;
    private bool _membersLoaded;

    public PENamespaceSymbol(ReflectionNamespaceTypeProvider reflectionTypeLoader, string name, Symbol containingSymbol, NamespaceSymbol? containingNamespace)
        : base(containingSymbol, null, containingNamespace, [], addAsMember: false)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _name = name;
        _metadataName = ComputeMetadataName();
        AddAsMember(null, containingNamespace);
    }

    public PENamespaceSymbol(ReflectionNamespaceTypeProvider reflectionTypeLoader, ReflectionNamespaceModule containingModule, string name, Symbol containingSymbol, NamespaceSymbol? containingNamespace)
        : base(containingSymbol, null, containingNamespace, [], addAsMember: false)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _module = containingModule;
        _name = name;
        _metadataName = ComputeMetadataName();
        AddAsMember(null, containingNamespace);
    }

    public override AssemblySymbol ContainingAssembly => ContainingModule!.ContainingAssembly!;
    public override ModuleSymbol ContainingModule => _module ?? ContainingNamespace!.ContainingModule!;
    public override string Name => _name;
    public override SymbolKind Kind => SymbolKind.Namespace;

    public override string MetadataName => IsGlobalNamespace ? "" : ToMetadataName();

    internal bool IsLoadingMembers
    {
        get
        {
            lock (_membersGate)
                return _membersLoading;
        }
    }

    public bool IsModule => _reflectionTypeLoader.UsesModuleDeclarations;
    public bool IsNamespace => true;
    public bool IsType => false;
    public bool IsGlobalNamespace => ContainingNamespace is null;

    void SymbolMemberContainer.AddMember(Symbol member) => AddMember(member);

    internal void AddMember(Symbol member)
    {
        lock (_membersGate)
        {
            _members.Add(member);
            if (_byName is not null)
                IndexMember(_byName, member);
        }
    }

    private bool IsSelectedDeclaration(Symbol symbol) => _reflectionTypeLoader.IsSelectedDeclaration(symbol);

    public ImmutableArray<Symbol> GetMembers()
    {
        EnsureMembersLoaded();
        lock (_membersGate)
            return _members.Where(IsSelectedDeclaration).ToImmutableArray();
    }

    private static void IndexMember(Dictionary<string, List<Symbol>> index, Symbol member)
    {
        var name = member.Name;
        if (index.TryGetValue(name, out var group))
            group.Add(member);
        else
            index[name] = [member];
    }

    // Called under _membersGate. Preserve registration order and apply selection at query time.
    private List<Symbol>? FindMembers(string name)
    {
        if (_members.Count == 0)
            return null;

        // A singleton already is its own name group. A later registration
        // will cause the next query to index both members.
        if (_members.Count == 1)
            return _members[0].Name == name ? _members : null;

        if (_byName is null)
        {
            var index = new Dictionary<string, List<Symbol>>(_members.Count, StringComparer.Ordinal);
            foreach (var member in _members)
                IndexMember(index, member);
            _byName = index;
        }

        return _byName.GetValueOrDefault(name);
    }

    public ImmutableArray<Symbol> GetMembers(string name)
    {
        EnsureMemberWithNameLoaded(name);
        lock (_membersGate)
        {
            var group = FindMembers(name);
            if (group is null)
                return [];
            if (group.Count == 1)
                return IsSelectedDeclaration(group[0]) ? [group[0]] : [];
            return group.Where(IsSelectedDeclaration).ToImmutableArray();
        }
    }

    public NamespaceSymbol? LookupNamespace(string name)
    {
        EnsureMemberWithNameLoaded(name);
        lock (_membersGate)
        {
            if (FindMembers(name) is { } group)
            {
                foreach (var member in group)
                {
                    if (member is NamespaceSymbol ns)
                        return ns;
                }
            }
        }

        return null;
    }

    public TypeSymbol? LookupType(string name)
    {
        EnsureMemberWithNameLoaded(name);
        NamedTypeSymbol? first = null;
        List<TypeSymbol>? multiple = null;
        var mixedArity = false;
        lock (_membersGate)
        {
            if (FindMembers(name) is { } group)
            {
                foreach (var member in group)
                {
                    if (member is not NamedTypeSymbol candidate || !IsSelectedDeclaration(candidate))
                        continue;

                    // Once arities differ only zero-arity declarations can win.
                    // Keep same-arity ties for the ordinary ambiguity rules.
                    if (!mixedArity && first is not null && first.Arity != candidate.Arity)
                    {
                        mixedArity = true;
                        if (first.Arity != 0)
                        {
                            first = null;
                            multiple = null;
                        }
                    }
                    if (mixedArity && candidate.Arity != 0)
                        continue;

                    if (first is null)
                        first = candidate;
                    else
                        (multiple ??= [first]).Add(candidate);
                }
            }
        }

        var type = multiple is null ? first : TypeLookupUtilities.SelectBestTypeByName(multiple);
        if (type is not null)
            return type;

        var fullName = GetFallbackName(name);
        var fallback = (ContainingAssembly as ReflectionAssemblySymbol)?.GetTypeByMetadataName(fullName);
        return fallback is not null && IsSelectedDeclaration(fallback) ? fallback : null;
    }

    // Cache the spelling only. Selection and registration can change after a miss.
    private string GetFallbackName(string name)
    {
        if (IsGlobalNamespace)
            return name;

        lock (_membersGate)
        {
            if (_loadedNames.TryGetValue(name, out var cached))
                return cached;

            // Full namespace loads skip individual name registration.
            var qualified = _metadataName + "." + name;
            _loadedNames.Add(name, qualified);
            return qualified;
        }
    }

    public bool IsMemberDefined(string name, out Symbol? symbol)
    {
        EnsureMemberWithNameLoaded(name);
        lock (_membersGate)
        {
            if (FindMembers(name) is { } group)
            {
                foreach (var member in group)
                {
                    if (IsSelectedDeclaration(member))
                    {
                        symbol = member;
                        return true;
                    }
                }
            }
        }

        symbol = null;
        return false;
    }

    public ImmutableArray<NamedTypeSymbol> GetExtensionMethodContainers(string methodName)
    {
        if (string.IsNullOrWhiteSpace(methodName))
            return ImmutableArray<NamedTypeSymbol>.Empty;

        var module = (ReflectionNamespaceModule)ContainingModule;
        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();

        foreach (var type in module.GetExtensionMethodContainersInNamespace(MetadataName, methodName))
        {
            if (module.GetType(type) is NamedTypeSymbol typeSymbol)
                builder.Add(typeSymbol);
        }

        return builder.ToImmutable();
    }

    public override string ToString() => IsGlobalNamespace ? "<global>" : ToMetadataName();

    public string ToMetadataName() => _metadataName;

    // Namespace ancestry is immutable; identity queries must not rebuild it.
    private string ComputeMetadataName()
    {
        var parts = new Stack<string>();
        for (NamespaceSymbol current = this; !current.IsGlobalNamespace; current = current.ContainingNamespace!)
            parts.Push(current.Name);

        return string.Join(".", parts);
    }

    private void EnsureMembersLoaded()
    {
        lock (_membersGate)
        {
            while (_membersLoading || _memberNamesLoading.Count > 0)
                Monitor.Wait(_membersGate);

            if (_membersLoaded)
                return;

            _membersLoading = true;
        }

        var loaded = false;
        try
        {
            var namespaceName = MetadataName;
            var module = (ReflectionNamespaceModule)ContainingModule;

            foreach (var type in module.GetTopLevelTypesInNamespace(namespaceName))
            {
                // IMPORTANT: Always intern types via the module's Type-based cache.
                // Creating symbols directly here bypasses the module cache and can create duplicate type symbols
                // (e.g., two instances of Result`2 with different loaded states).
                _ = module.GetType(type);
            }

            foreach (var childName in module.GetDirectNestedNamespaceNames(namespaceName))
            {
                var fullName = string.IsNullOrEmpty(namespaceName)
                    ? childName
                    : namespaceName + "." + childName;
                _ = module.GetOrCreateNamespaceSymbol(fullName);
            }

            ImmutableArray<ReflectionAssemblySymbol> assemblyMembers;
            lock (_membersGate)
                assemblyMembers = _members.OfType<ReflectionAssemblySymbol>().ToImmutableArray();

            foreach (var member in assemblyMembers)
                member.Complete();
            loaded = true;
        }
        finally
        {
            lock (_membersGate)
            {
                _membersLoaded = loaded;
                _membersLoading = false;
                Monitor.PulseAll(_membersGate);
            }
        }
    }

    private void EnsureMemberWithNameLoaded(string name)
    {
        if (string.IsNullOrEmpty(name))
        {
            EnsureMembersLoaded();
            return;
        }

        lock (_membersGate)
        {
            while (_membersLoading || _memberNamesLoading.Contains(name))
                Monitor.Wait(_membersGate);

            if (_membersLoaded || _loadedNames.ContainsKey(name))
                return;

            _memberNamesLoading.Add(name);
        }

        string? loadedName = null;
        try
        {
            var namespaceName = MetadataName;
            var module = (ReflectionNamespaceModule)ContainingModule;

            foreach (var type in module.GetTopLevelTypesInNamespace(namespaceName, name))
                _ = module.GetType(type);

            var childNamespaceName = string.IsNullOrEmpty(namespaceName)
                ? name
                : namespaceName + "." + name;

            if (module.MetadataNamespaceExists(childNamespaceName))
                _ = module.GetOrCreateNamespaceSymbol(childNamespaceName);
            loadedName = childNamespaceName;
        }
        finally
        {
            lock (_membersGate)
            {
                if (loadedName is not null)
                    _loadedNames.Add(name, loadedName);
                _memberNamesLoading.Remove(name);
                Monitor.PulseAll(_membersGate);
            }
        }
    }
}
