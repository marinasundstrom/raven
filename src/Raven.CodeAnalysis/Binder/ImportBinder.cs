using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

namespace Raven.CodeAnalysis;

class ImportBinder : Binder, ImportMemberServices, UnionCaseImports
{
    private readonly Lazy<ScopedExtensionSearch> _extensions;
    private readonly IReadOnlyList<NamespaceOrTypeSymbol> _namespaceOrTypeScopeImports;
    private readonly IReadOnlyList<TypeSymbol> _typeImports;
    private readonly IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> _aliases;

    public ImportBinder(
        Binder parent,
        IReadOnlyList<NamespaceOrTypeSymbol> namespaceOrTypeScopeImports,
        IReadOnlyList<TypeSymbol> typeImports,
        IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> aliases)
        : base(parent)
    {
        _namespaceOrTypeScopeImports = namespaceOrTypeScopeImports;
        _typeImports = typeImports;
        _aliases = aliases;
        _extensions = new(() => new ScopedExtensionSearch(this,
            new ExtensionAggregation(this, ParentBinder, null, _namespaceOrTypeScopeImports, _typeImports)));
    }

    private ImportScopeLookup Imports => new(this, _namespaceOrTypeScopeImports, _typeImports, _aliases);

    public override TypeSymbol? LookupType(string name) => Imports.LookupType(name);

    public override Symbol? LookupSymbol(string name) => LookupSymbols(name).FirstOrDefault();

    public override NamespaceSymbol? LookupNamespace(string name) => Imports.LookupNamespace(name);

    /// <summary>
    /// Gets namespaces and types whose members are in scope.
    /// </summary>
    public IReadOnlyList<NamespaceOrTypeSymbol> GetImportedNamespacesOrTypeScopes() => _namespaceOrTypeScopeImports;

    /// <summary>
    /// Get types that have been explicitly imported.
    /// </summary>
    public IReadOnlyList<TypeSymbol> GetImportedTypes() => _typeImports;

    /// <summary>
    /// Gets a dictionary with the mapping from alias to resolved symbols.
    /// </summary>
    public IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> GetAliases() => _aliases;

    public override IEnumerable<Symbol> LookupSymbols(string name)
        => ImportMemberLookup.LookupSymbols(this, _namespaceOrTypeScopeImports, _typeImports, _aliases, name);

    ImmutableArray<Symbol> ImportMemberServices.GetImportedNamespaceMembers(NamespaceSymbol scope, string name)
    {
        var compilation = Compilation;
        var options = compilation.Options;
        return compilation.GetNamespaceMembers(scope, name, options.AllowNamespaceMembers && options.AllowNamespaceMemberImports);
    }

    internal static bool IsImportableTypeScopeMember(Symbol member)
        => ImportMemberLookup.IsImportableTypeScopeMember(member);

    TypeSymbol? UnionCaseImports.ResolveTypeFromNamespaceName(NamespaceSymbol scope)
        => ImportMemberLookup.ResolveTypeFromNamespaceName(this, scope);

    internal bool TryResolveTypeFromNamespaceName(NamespaceSymbol namespaceSymbol, [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = ImportMemberLookup.ResolveTypeFromNamespaceName(this, namespaceSymbol);
        return type is not null;
    }

    protected override ExtensionSearch? GetExtensionSource(bool cachedOnly)
        => ScopedExtensionSearch.Resolve(_extensions, cachedOnly);

    protected override void CollectImportedScopesForTypeResolution(List<NamespaceOrTypeSymbol> scopes)
    {
        // Nearest imports precede ancestor imports and namespace scopes.
        foreach (var scope in _namespaceOrTypeScopeImports)
        {
            if (scope is not null)
                AddTypeResolutionScopeIfMissing(scopes, scope);
        }

        base.CollectImportedScopesForTypeResolution(scopes);
    }
}
