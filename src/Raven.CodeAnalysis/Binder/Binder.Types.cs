using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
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
    {
        // Built-in names cannot be shadowed by imports or type parameters.
        if (syntax is PredefinedTypeSyntax or UnitTypeSyntax)
            return BindBuiltInType(Compilation, syntax);

        var mergedTypeParams = TypeParameterScope.Collect(ContainingSymbol, options?.TypeParameterSubstitutions,
            preferSubstitutions: options?.SubstitutionPrecedence != SubstitutionPrecedence.BinderWins);
        var importedScopes = options?.ImportedScopesOverride ?? GetImportedScopesForTypeResolution();
        var allowBinderLookup = options?.ImportedScopesOverride is null;

        return BindTypeCore(syntax, mergedTypeParams, importedScopes, allowBinderLookup);
    }

    // -----------------------------
    // Core dispatcher (unifies generic arg resolution)
    // -----------------------------

    private ResolveTypeResult BindTypeCore(
        TypeSyntax syntax,
        IReadOnlyDictionary<string, TypeSymbol> typeParams,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes,
        bool allowBinderLookup)
        => BindTypeCore(syntax, new TypeBindingContext(this, typeParams, importedScopes, allowBinderLookup));

    private readonly struct TypeBindingContext(Binder binder,
        IReadOnlyDictionary<string, TypeSymbol> typeParams,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes,
        bool allowBinderLookup) : TypeDispatchServices, IdentifierBindingServices, QualifiedNameBindingServices
    {
        public TypeBindingServices Services => binder.Compilation;
        public bool IsUnsafeEnabled => binder.IsUnsafeEnabled;

        public ResolveTypeResult Resolve(TypeSyntax syntax) => BindTypeCore(syntax, this);

        public ResolveTypeResult ResolveIdentifier(IdentifierNameSyntax syntax)
            => BindIdentifier(syntax, this);

        public bool HasNativeSelfContract => binder.Compilation.HasNativeSelfContract;

        public NamedTypeSymbol? FindSelfOwner()
        {
            for (Binder? scope = binder; scope is not null; scope = scope.ParentBinder)
            {
                var symbol = scope.ContainingSymbol;
                if ((symbol as NamedTypeSymbol ?? symbol?.ContainingType) is { } owner)
                    return owner;
            }

            return null;
        }

        public NamedTypeSymbol? ResolveRuntimeSelfType() => binder.Compilation.ResolveRuntimeSelfType();

        public TypeSymbol? LookupSubstitution(string name)
            => typeParams.TryGetValue(name, out var type) ? type : null;

        public TypeSymbol? LookupLocalType(string name)
            => allowBinderLookup ? binder.LookupType(name) : null;

        public NamedTypeSymbol? LookupAccessibleType(string name, int arity)
            => allowBinderLookup ? binder.FindAccessibleNamedType(name, arity) : null;

        public NamedTypeLookupResult LookupImportedType(string name, int? arity)
            => binder.LookupNamedTypeByParts([name], importedScopes, arity);

        public GenericTypeConstructionServices Construction => binder.Compilation;
        public bool SupportsFunctionReturnTypeProjection => binder.Compilation.SupportsFunctionReturnTypeProjection;
        public TypeSymbol UnitType => binder.Compilation.GetSpecialType(SpecialType.System_Unit);

        public ResolveTypeResult ResolveGeneric(GenericNameSyntax syntax) => BindGenericName(syntax, this);

        public ResolveTypeResult ResolveQualified(QualifiedNameSyntax syntax) => BindQualifiedName(syntax, this);

        public NamespaceSymbol? LookupNamespace(NameSyntax name)
            => allowBinderLookup ? binder.ResolveNamespace(name) : null;

        public ImmutableArray<Symbol> GetNamespaceMembers(NamespaceSymbol scope, string name)
        {
            if (binder.Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
                binder.Compilation.TryDeclareIndexedSourceType(scope, name, out _);
            return scope.GetMembers(name);
        }

        public NamedTypeSymbol? LookupMetadataDefinition(string metadataName)
            => binder.Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed
                ? binder.Compilation.SymbolLookup.GetTypeByMetadataNameMetadataOnly(metadataName)
                : binder.Compilation.GetTypeByMetadataName(metadataName);

        public NamedTypeLookupResult LookupQualifiedType(string[] parts, int? arity)
            => binder.LookupNamedTypeByParts(parts, importedScopes, arity);

        public TypeSymbol ErrorTypeSymbol => binder.Compilation.ErrorTypeSymbol;

        public TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements)
            => binder.Compilation.CreateTupleTypeSymbol(elements);

        public TypeSymbol CreateFunction(TypeSymbol[] parameters, TypeSymbol returnType)
            => binder.Compilation.CreateFunctionTypeSymbol(parameters, returnType);

        public bool SupportsIntersectionTypes => binder.Compilation.SupportsIntersectionTypes;
        public bool UsesStructuralCompositions => binder.Compilation.UsesStructuralCompositions;

        public TypeSymbol CreateIntersection(TypeSymbol[] types)
            => binder.Compilation.CreateIntersectionTypeSymbol(types);

        public TypeSymbol CreateStructuralUnion(TypeSymbol[] types)
            => binder.Compilation.CreateStructuralUnionTypeSymbol(types);

        public TypeSymbol? CreateCarrierUnion(TypeSymbol[] types)
        {
            var definition = binder.Compilation.GetTypeByMetadataName($"System.Union`{types.Length}");
            return definition?.TypeParameters.Length == types.Length ? definition.Construct(types) : null;
        }
    }

    // -----------------------------
    // Type arguments (shared, binder-aware, options-preserving)
    // -----------------------------

    private TypeArgumentResolution BindTypeArguments(
        TypeArgumentListSyntax list,
        IReadOnlyDictionary<string, TypeSymbol> typeParams,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes,
        bool allowBinderLookup)
        => BindTypeArguments(list, new TypeBindingContext(this, typeParams, importedScopes, allowBinderLookup));

    private IReadOnlyDictionary<string, TypeSymbol> GetInScopeTypeParameters()
        => TypeParameterScope.Collect(ContainingSymbol);

    /// <summary>
    /// Returns a query-owned sequence of type lookup scopes, preserving import
    /// precedence and deduplicating by reference identity.
    /// </summary>
    protected IReadOnlyList<NamespaceOrTypeSymbol> GetImportedScopesForTypeResolution()
    {
        var scopes = new List<NamespaceOrTypeSymbol>(capacity: 8);
        CollectImportedScopesForTypeResolution(scopes);
        return scopes;
    }

    /// <summary>
    /// Appends this binder's scopes to the current query. Import binders prepend
    /// their imports before delegating here; namespace scopes follow their parents.
    /// </summary>
    protected virtual void CollectImportedScopesForTypeResolution(List<NamespaceOrTypeSymbol> scopes)
    {
        ParentBinder?.CollectImportedScopesForTypeResolution(scopes);

        if (CurrentNamespace is { } currentNamespace)
            AddTypeResolutionScopeIfMissing(scopes, currentNamespace);

        // The root contributes global scopes once per query, at the same position
        // as inherited scopes. Never retain them across declaration-completion states.
        if (ParentBinder is not null)
            return;

        if (Compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
        {
            foreach (var globalRoot in Compilation.SymbolLookup.EnumerateGlobalNamespaceRoots())
                AddTypeResolutionScopeIfMissing(scopes, globalRoot);
        }
        else
        {
            AddTypeResolutionScopeIfMissing(scopes, Compilation.GlobalNamespace);
        }
    }

    protected static void AddTypeResolutionScopeIfMissing(
        List<NamespaceOrTypeSymbol> scopes, NamespaceOrTypeSymbol scope)
    {
        for (var i = 0; i < scopes.Count; i++)
        {
            if (ReferenceEquals(scopes[i], scope))
                return;
        }

        scopes.Add(scope);
    }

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
        ResolveTypeResult result;
        if (reportDiagnostics)
        {
            result = BindTypeSyntax(syntax, options);
        }
        else
        {
            using (_diagnostics.CreateNonReportingScope())
                result = BindTypeSyntax(syntax, options);
        }

        if (result.Success && result.ResolvedType is NamedTypeSymbol boundNamedType)
        {
            namedType = boundNamedType;
            return true;
        }

        if (reportDiagnostics)
            ReportResolveTypeResultDiagnostics(result, syntax);

        namedType = null;
        return false;
    }
}
