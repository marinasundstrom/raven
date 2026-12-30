using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface TypeBindingHost : TypeResolutionScope
{
    TypeBindingRuntime Runtime { get; }
    bool IsUnsafeEnabled { get; }
    TypeSymbol? LookupType(string name);
    NamedTypeSymbol? FindAccessibleNamedType(string name, int arity);
    NamespaceSymbol? ResolveNamespace(NameSyntax name);
}

internal interface TypeBindingRuntime : TypeBindingServices, GenericTypeConstructionServices, CompilationLookupServices
{
    bool HasNativeSelfContract { get; }
    NamedTypeSymbol? ResolveRuntimeSelfType();
    bool SupportsFunctionReturnTypeProjection { get; }
    bool SupportsIntersectionTypes { get; }
    bool UsesStructuralCompositions { get; }
    TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements);
    TypeSymbol CreateFunctionTypeSymbol(TypeSymbol[] parameterTypes, TypeSymbol returnType);
    TypeSymbol CreateIntersectionTypeSymbol(params TypeSymbol[] constituentTypes);
    TypeSymbol CreateStructuralUnionTypeSymbol(params TypeSymbol[] constituentTypes);
    TypeSymbol? CreateCarrierUnion(TypeSymbol[] types);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult ResolveTypeSyntax(TypeBindingHost binder, TypeSyntax syntax, TypeResolutionOptions? options)
    {
        // Built-ins cannot be shadowed and need no scope walk.
        var runtime = binder.Runtime;
        if (syntax is PredefinedTypeSyntax or UnitTypeSyntax)
            return BindBuiltInType(runtime, syntax);

        var typeParams = TypeParameterScope.Collect(binder.ContainingSymbol, options?.TypeParameterSubstitutions,
            preferSubstitutions: options?.SubstitutionPrecedence != SubstitutionPrecedence.BinderWins);
        var supplied = options?.ImportedScopesOverride;
        var scopes = supplied ?? TypeResolutionScopes.Collect(binder);
        return BindTypeCore(syntax, new TypeBindingContext(binder, runtime, typeParams, scopes, supplied is null));
    }

    private readonly struct TypeBindingContext(TypeBindingHost binder, TypeBindingRuntime runtime,
        IReadOnlyDictionary<string, TypeSymbol> typeParams,
        IReadOnlyList<NamespaceOrTypeSymbol> importedScopes,
        bool allowBinderLookup) : TypeDispatchServices, IdentifierBindingServices, QualifiedNameBindingServices
    {
        public TypeBindingServices Services => runtime;
        public bool IsUnsafeEnabled => binder.IsUnsafeEnabled;

        public ResolveTypeResult Resolve(TypeSyntax syntax) => BindTypeCore(syntax, this);

        public ResolveTypeResult ResolveProjection(AssociatedTypeSyntax syntax)
        {
            if (!runtime.HasNativeSelfContract)
                return Fail(((TypeSyntaxLookupServices)runtime).ErrorTypeSymbol, syntax, TypeResolutionFailureKind.AssociatedTypeNotSupported);
            string? name = AssociatedTypeBinding.ReceiverName(syntax);
            if (name == "Self" && FindSelfOwner() is { } owner && AssociatedTypeBinding.Slot(owner, syntax.Member.ValueText) >= 0)
                return new ResolveTypeResult
                {
                    ResolvedType = owner.TypeParameters[AssociatedTypeBinding.Slot(owner, syntax.Member.ValueText)],
                    Projection = AssociatedTypeBinding.Project(owner, owner, syntax.Member.ValueText)
                };
            var receiver = name is null ? null : LookupSubstitution(name);
            var matches = AssociatedTypeBinding.FindOwners(syntax, receiver);
            if (matches.Length == 1)
            {
                var info = AssociatedTypeBinding.Project(receiver!, matches[0], syntax.Member.ValueText);
                return new ResolveTypeResult { ResolvedType = info.BoundType, Projection = info };
            }
            return matches.IsEmpty ? Fail(((TypeSyntaxLookupServices)runtime).ErrorTypeSymbol, syntax, TypeResolutionFailureKind.TypeNotFound)
                : new ResolveTypeResult { ResolvedType = ((TypeSyntaxLookupServices)runtime).ErrorTypeSymbol, IsAmbiguous = true, AmbiguousCandidates = matches };
        }

        public ResolveTypeResult ResolveIdentifier(IdentifierNameSyntax syntax)
            => BindIdentifier(syntax, this);

        public bool HasNativeSelfContract => runtime.HasNativeSelfContract;

        public NamedTypeSymbol? FindSelfOwner() => TypeResolutionScopes.FindSelfOwner(binder);

        public NamedTypeSymbol? ResolveRuntimeSelfType() => runtime.ResolveRuntimeSelfType();

        public TypeSymbol? LookupSubstitution(string name)
            => typeParams.TryGetValue(name, out var type) ? type : null;

        public TypeSymbol? LookupLocalType(string name)
            => allowBinderLookup ? binder.LookupType(name) : null;

        public NamedTypeSymbol? LookupAccessibleType(string name, int arity)
            => allowBinderLookup ? binder.FindAccessibleNamedType(name, arity) : null;

        public NamedTypeLookupResult LookupImportedType(string name, int? arity)
            => NamedTypeLookup.Find(runtime, [name], importedScopes, arity);

        public GenericTypeConstructionServices Construction => runtime;
        public bool SupportsFunctionReturnTypeProjection => runtime.SupportsFunctionReturnTypeProjection;
        public TypeSymbol UnitType => runtime.GetSpecialType(SpecialType.System_Unit);

        public ResolveTypeResult ResolveGeneric(GenericNameSyntax syntax) => BindGenericName(syntax, this);

        public ResolveTypeResult ResolveQualified(QualifiedNameSyntax syntax) => BindQualifiedName(syntax, this);

        public NamespaceSymbol? LookupNamespace(NameSyntax name)
            => allowBinderLookup ? binder.ResolveNamespace(name) : null;

        public ImmutableArray<Symbol> GetNamespaceMembers(NamespaceSymbol scope, string name)
        {
            if (runtime.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
                runtime.DeclareIndexedSourceType(scope, name);
            return scope.GetMembers(name);
        }

        public NamedTypeSymbol? LookupMetadataDefinition(string metadataName)
            => runtime.IsSourceNamespaceLookupDeclarationCompletionSuppressed
                ? binder.SymbolLookup.GetTypeByMetadataNameMetadataOnly(metadataName)
                : Services.GetTypeByMetadataName(metadataName);

        public NamedTypeLookupResult LookupQualifiedType(string[] parts, int? arity)
            => NamedTypeLookup.Find(runtime, parts, importedScopes, arity);

        public TypeSymbol ErrorTypeSymbol => Services.ErrorTypeSymbol;

        public TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements)
            => runtime.CreateTuple(elements);

        public TypeSymbol CreateFunction(TypeSymbol[] parameters, TypeSymbol returnType)
            => runtime.CreateFunctionTypeSymbol(parameters, returnType);

        public bool SupportsIntersectionTypes => runtime.SupportsIntersectionTypes;
        public bool UsesStructuralCompositions => runtime.UsesStructuralCompositions;

        public TypeSymbol CreateIntersection(TypeSymbol[] types)
            => runtime.CreateIntersectionTypeSymbol(types);

        public TypeSymbol CreateStructuralUnion(TypeSymbol[] types)
            => runtime.CreateStructuralUnionTypeSymbol(types);

        public TypeSymbol? CreateCarrierUnion(TypeSymbol[] types) => runtime.CreateCarrierUnion(types);
    }
}
