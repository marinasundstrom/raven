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

    public override NamespaceSymbol? DeclaredNamespace => _namespaceSymbol;

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
        => NamespaceScopeLookup.LookupSymbols(this, name);

    public override TypeSymbol? LookupType(string name)
        => NamespaceScopeLookup.LookupType(this, name);

    public override NamespaceSymbol? LookupNamespace(string name)
        => NamespaceScopeLookup.LookupNamespace(this, name);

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
