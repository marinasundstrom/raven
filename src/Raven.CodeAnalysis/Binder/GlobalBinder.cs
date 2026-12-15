using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

sealed class GlobalBinder : Binder
{
    private readonly NamespaceSymbol _currentNamespace;

    public GlobalBinder(Compilation compilation) : base(null!)
    {
        Compilation = compilation;
        compilation.EnsureSetup();
        _currentNamespace = compilation.SourceGlobalNamespace;
    }

    public override Compilation Compilation { get; }

    public override NamespaceSymbol? DeclaredNamespace => _currentNamespace;

    public override TypeSymbol? LookupType(string name)
    {
        var type = base.LookupType(name); // Look in CurrentNamespace

        if (type != null)
            return type;

        // Fallback to global metadata-based lookup. Semantic-query binder paths
        // suppress source namespace completion and should not initialize all
        // source declarations just to probe a metadata type.
        return Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed
            ? Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(name)
            : Compilation.SymbolLookup.GetTypeByMetadataNameSourceFirst(name);
    }

    public override IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Methods(this, _currentNamespace, name, receiverType, includePartialMatches, isStatic: false);

    public override IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name)
        => ExtensionScopeLookup.MethodsByName(this, _currentNamespace, name);

    public override IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Properties(this, _currentNamespace, name, receiverType, includePartialMatches, isStatic: false);

    public override IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Methods(this, _currentNamespace, name, receiverType, includePartialMatches, isStatic: true);

    public override IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Properties(this, _currentNamespace, name, receiverType, includePartialMatches, isStatic: true);
}
