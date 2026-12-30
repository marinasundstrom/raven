using System.Collections.Generic;

namespace Raven.CodeAnalysis;

sealed class GlobalBinder : Binder
{
    public GlobalBinder(Compilation compilation) : this(compilation, compilation) { }

    internal GlobalBinder(Compilation compilation, BinderRuntime runtime) : base(null)
    {
        Compilation = compilation;
        BindingRuntime = runtime;
        runtime.EnsureSetup();
        DeclaredNamespace = runtime.SourceGlobalNamespace
            ?? throw new InvalidOperationException("The source namespace is unavailable before module creation.");
    }

    public override Compilation Compilation { get; }

    protected override BinderRuntime BindingRuntime { get; }

    public override NamespaceSymbol DeclaredNamespace { get; }

    public override TypeSymbol? LookupType(string name)
    {
        if (base.LookupType(name) is { } type)
            return type;

        // A metadata probe must not force completion of all source declarations.
        var runtime = BindingRuntime;
        return runtime.IsSourceNamespaceLookupDeclarationCompletionSuppressed
            ? runtime.SymbolLookup.GetTypeByMetadataNameMetadataOnly(name)
            : runtime.SymbolLookup.GetTypeByMetadataNameSourceFirst(name);
    }

    public override IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Methods(this, DeclaredNamespace, name, receiverType, includePartialMatches, isStatic: false);

    public override IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name)
        => ExtensionScopeLookup.MethodsByName(this, DeclaredNamespace, name);

    public override IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Properties(this, DeclaredNamespace, name, receiverType, includePartialMatches, isStatic: false);

    public override IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Methods(this, DeclaredNamespace, name, receiverType, includePartialMatches, isStatic: true);

    public override IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches = false)
        => ExtensionScopeLookup.Properties(this, DeclaredNamespace, name, receiverType, includePartialMatches, isStatic: true);
}
