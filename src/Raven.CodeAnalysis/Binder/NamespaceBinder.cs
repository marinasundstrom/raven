using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

class NamespaceBinder : Binder
{
    private readonly Lazy<ScopedExtensionSearch> _extensions;
    private readonly NamespaceSymbol _namespaceSymbol;
    private readonly List<SourceNamedTypeSymbol> _declaredTypes = [];

    public NamespaceBinder(Binder parent, NamespaceSymbol ns)
        : base(parent)
    {
        _namespaceSymbol = ns;
        _extensions = new(() => new ScopedExtensionSearch(this,
            new ExtensionAggregation(this, ParentBinder, _namespaceSymbol, [], [])));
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

    protected override ExtensionSearch? GetExtensionSource(bool cachedOnly)
        => ScopedExtensionSearch.Resolve(_extensions, cachedOnly);
}
