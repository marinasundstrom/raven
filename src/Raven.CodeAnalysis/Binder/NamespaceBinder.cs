using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class NamespaceBinder : Binder
{
    private readonly BinderExtensionCache<MethodSymbol> _extensionMethodCache;
    private readonly BinderExtensionCache<PropertySymbol> _extensionPropertyCache;
    private readonly BinderExtensionCache<MethodSymbol> _extensionStaticMethodCache;
    private readonly BinderExtensionCache<PropertySymbol> _extensionStaticPropertyCache;
    private readonly BinderExtensionNameCache _extensionMethodNameCache;
    private readonly NamespaceSymbol _namespaceSymbol;
    private readonly List<SourceNamedTypeSymbol> _declaredTypes = [];

    public NamespaceBinder(Binder parent, NamespaceSymbol ns)
        : base(parent)
    {
        _extensionMethodNameCache = new(LookupExtensionMethodsByNameCore);
        _extensionMethodCache = new(LookupExtensionMethodsCore);
        _extensionPropertyCache = new(LookupExtensionPropertiesCore);
        _extensionStaticMethodCache = new(LookupExtensionStaticMethodsCore);
        _extensionStaticPropertyCache = new(LookupExtensionStaticPropertiesCore);
        _namespaceSymbol = ns;
    }

    public override NamespaceSymbol? CurrentNamespace => _namespaceSymbol;

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
    {
        var boundary = ParentBinder?.CurrentNamespace?.ToMetadataName();
        for (NamespaceSymbol? scope = _namespaceSymbol; scope is not null; scope = scope.ContainingNamespace)
        {
            if (LookupTypeInNamespace(scope, name, includeGlobalFallback: false) is { } type)
            {
                yield return type;
                // Preserve same-scope arity alternatives without admitting an
                // unrelated type family from an outer namespace.
                foreach (var sibling in type.ContainingNamespace?.GetTypeMembers(name) ?? [])
                    if (!SymbolEqualityComparer.Default.Equals(sibling, type))
                        yield return sibling;
                yield break;
            }

            if (scope.ToMetadataName() == boundary)
                break;
        }

        foreach (var symbol in base.LookupSymbols(name))
            yield return symbol;
    }

    public override TypeSymbol? LookupType(string name)
    {
        // Dotted namespace declarations need not have a binder for every part.
        // Stop at the parent binder's namespace so its imports run before farther scopes.
        var boundary = ParentBinder?.CurrentNamespace?.ToMetadataName();
        for (NamespaceSymbol? scope = _namespaceSymbol; scope is not null; scope = scope.ContainingNamespace)
        {
            if (LookupTypeInNamespace(scope, name, includeGlobalFallback: false) is { } type)
                return type;
            if (scope.ToMetadataName() == boundary)
                break;
        }
        return ParentBinder?.LookupType(name);
    }

    public override NamespaceSymbol? LookupNamespace(string name)
    {
        var boundary = ParentBinder?.CurrentNamespace?.ToMetadataName();
        for (NamespaceSymbol? scope = _namespaceSymbol; scope is not null; scope = scope.ContainingNamespace)
        {
            if (Compilation.SymbolLookup.LookupNamespaceSourceFirst(scope, name, includeGlobalFallback: false) is { } result)
                return result;
            if (scope.ToMetadataName() == boundary)
                break;
        }
        return ParentBinder?.LookupNamespace(name);
    }

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        if (node is BaseNamespaceDeclarationSyntax)
            return _namespaceSymbol;

        return base.BindDeclaredSymbol(node);
    }

    public void DeclareType(SourceNamedTypeSymbol type)
    {
        _declaredTypes.Add(type);
    }

    public IEnumerable<SourceNamedTypeSymbol> DeclaredTypes => _declaredTypes;

    public NamespaceSymbol NamespaceSymbol => _namespaceSymbol;

    public override IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => _extensionMethodCache.Lookup(this, name, receiverType, includePartialMatches);

    public override IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name)
        => _extensionMethodNameCache.Lookup(this, name);

    public override bool TryGetCachedExtensionMethods(
        string? name,
        TypeSymbol receiverType,
        bool includePartialMatches,
        out ImmutableArray<MethodSymbol> methods)
        => _extensionMethodCache.TryGetCachedInScope(this, name, receiverType, includePartialMatches, out methods);

    public override IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => _extensionPropertyCache.Lookup(this, name, receiverType, includePartialMatches);

    public override bool TryGetCachedExtensionProperties(
        string? name,
        TypeSymbol receiverType,
        bool includePartialMatches,
        out ImmutableArray<PropertySymbol> properties)
        => _extensionPropertyCache.TryGetCachedInScope(this, name, receiverType, includePartialMatches, out properties);

    public override IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => _extensionStaticMethodCache.Lookup(this, name, receiverType, includePartialMatches);

    public override bool TryGetCachedExtensionStaticMethods(
        string? name,
        TypeSymbol receiverType,
        bool includePartialMatches,
        out ImmutableArray<MethodSymbol> methods)
        => _extensionStaticMethodCache.TryGetCachedInScope(this, name, receiverType, includePartialMatches, out methods);

    public override IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => _extensionStaticPropertyCache.Lookup(this, name, receiverType, includePartialMatches);

    public override bool TryGetCachedExtensionStaticProperties(
        string? name,
        TypeSymbol receiverType,
        bool includePartialMatches,
        out ImmutableArray<PropertySymbol> properties)
        => _extensionStaticPropertyCache.TryGetCachedInScope(this, name, receiverType, includePartialMatches, out properties);

    private ImmutableArray<MethodSymbol> LookupExtensionMethodsCore(string? name, TypeSymbol receiverType, bool includePartialMatches)
    {
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        candidates.AddRange(ExtensionScopeLookup.Methods(this, _namespaceSymbol, name, receiverType, includePartialMatches, isStatic: false));
        candidates.AddRange(base.LookupExtensionMethods(name, receiverType, includePartialMatches));
        return candidates.ToImmutable();
    }

    private ImmutableArray<MethodSymbol> LookupExtensionMethodsByNameCore(string name)
    {
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        candidates.AddRange(ExtensionScopeLookup.MethodsByName(this, _namespaceSymbol, name));
        candidates.AddRange(base.LookupExtensionMethodsByName(name));
        return candidates.ToImmutable();
    }

    private ImmutableArray<PropertySymbol> LookupExtensionPropertiesCore(string? name, TypeSymbol receiverType, bool includePartialMatches)
    {
        var candidates = new ExtensionCandidateBuilder<PropertySymbol>();
        candidates.AddRange(ExtensionScopeLookup.Properties(this, _namespaceSymbol, name, receiverType, includePartialMatches, isStatic: false));
        candidates.AddRange(base.LookupExtensionProperties(name, receiverType, includePartialMatches));
        return candidates.ToImmutable();
    }

    private ImmutableArray<MethodSymbol> LookupExtensionStaticMethodsCore(string? name, TypeSymbol receiverType, bool includePartialMatches)
    {
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        candidates.AddRange(ExtensionScopeLookup.Methods(this, _namespaceSymbol, name, receiverType, includePartialMatches, isStatic: true));
        candidates.AddRange(base.LookupExtensionStaticMethods(name, receiverType, includePartialMatches));
        return candidates.ToImmutable();
    }

    private ImmutableArray<PropertySymbol> LookupExtensionStaticPropertiesCore(string? name, TypeSymbol receiverType, bool includePartialMatches)
    {
        var candidates = new ExtensionCandidateBuilder<PropertySymbol>();
        candidates.AddRange(ExtensionScopeLookup.Properties(this, _namespaceSymbol, name, receiverType, includePartialMatches, isStatic: true));
        candidates.AddRange(base.LookupExtensionStaticProperties(name, receiverType, includePartialMatches));
        return candidates.ToImmutable();
    }
}
