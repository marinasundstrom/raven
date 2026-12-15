using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder : TypeBindingHost, NameResolutionHost
{
    // -----------------------------
    // Public/Protected entry points (Roslyn-ish)
    // -----------------------------

    public ResolveTypeResult BindType(TypeSyntax syntax)
        => BindTypeSyntax(syntax, options: null);

    public ResolveTypeResult BindType(TypeSyntax syntax, TypeResolutionOptions? options)
        => BindTypeSyntax(syntax, options);

    public ResolveTypeResult BindTypeSyntax(TypeSyntax syntax)
        => BindTypeSyntax(syntax, options: null);

    public ResolveTypeResult BindTypeSyntax(TypeSyntax syntax, TypeResolutionOptions? options)
        => ResolveTypeSyntax(this, syntax, options);

    TypeBindingRuntime TypeBindingHost.Runtime => Compilation;
    bool TypeBindingHost.IsUnsafeEnabled => IsUnsafeEnabled;
    NamedTypeSymbol? TypeBindingHost.FindAccessibleNamedType(string name, int arity) => FindAccessibleNamedType(name, arity);
    NamespaceSymbol? TypeBindingHost.ResolveNamespace(NameSyntax name) => ResolveNamespace(this, name);

    protected Symbol? ResolveName(NameSyntax name) => ResolveName(this, name);

    private TypeArgumentResolution BindTypeArguments(
        TypeArgumentListSyntax list,
        IReadOnlyDictionary<string, TypeSymbol> typeParams,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes,
        bool allowBinderLookup)
        => BindTypeArguments(list, new TypeBindingContext(this, Compilation, typeParams, importedScopes, allowBinderLookup));

    private IReadOnlyDictionary<string, TypeSymbol> GetInScopeTypeParameters()
        => TypeParameterScope.Collect(ContainingSymbol);

    /// <summary>
    /// Returns a query-owned sequence of type lookup scopes, preserving import
    /// precedence and deduplicating by reference identity.
    /// </summary>
    protected IReadOnlyList<NamespaceOrTypeSymbol> GetImportedScopesForTypeResolution()
        => TypeResolutionScopes.Collect(this);

    /// <summary>
    /// Lookup a named type by a sequence of name parts (e.g. ["System","Collections","Generic","IEnumerable"]).
    /// The search starts from each provided scope; ambiguity is reported if multiple distinct types match.
    /// A non-null <paramref name="arity"/> requests an exact terminal-segment arity. A null arity leaves
    /// the terminal segment open so inference-capable callers can retain a generic definition; when both
    /// generic and non-generic definitions exist, the non-generic definition is preferred.
    /// </summary>
    protected NamedTypeLookupResult LookupNamedTypeByParts(string[] parts,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes, int? arity = null)
        => NamedTypeLookup.Find(Compilation, parts, importedScopes, arity);

    internal bool TryResolveNamedTypeFromTypeSyntax(TypeSyntax syntax, out NamedTypeSymbol? namedType)
    {
        return TryBindNamedTypeFromTypeSyntax(syntax, out namedType, reportDiagnostics: true);
    }

    internal bool TryBindNamedTypeFromTypeSyntax(
        TypeSyntax syntax,
        out NamedTypeSymbol? namedType,
        TypeResolutionOptions? options = null,
        bool reportDiagnostics = false)
    {
        namedType = BindNamedType(this, syntax, options, reportDiagnostics);
        return namedType is not null;
    }
}
