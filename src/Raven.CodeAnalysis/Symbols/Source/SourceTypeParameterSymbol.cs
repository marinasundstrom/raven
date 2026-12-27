using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Symbols;

internal sealed class SourceTypeParameterSymbol : SourceSymbol, ITypeParameterSymbol
{
    private ImmutableArray<ITypeSymbol> _constraintTypes;

    public SourceTypeParameterSymbol(
        string name,
        ISymbol containingSymbol,
        INamedTypeSymbol? containingType,
        INamespaceSymbol? containingNamespace,
        Location[] locations,
        SyntaxReference[] declaringSyntaxReferences,
        int ordinal,
        TypeParameterConstraintKind constraintKind,
        ImmutableArray<SyntaxReference> constraintTypeReferences,
        VarianceKind variance)
        : base(SymbolKind.TypeParameter, name, containingSymbol, containingType, containingNamespace, locations, declaringSyntaxReferences)
    {
        Ordinal = ordinal;
        _declaredConstraintKind = constraintKind;
        ConstraintKind = constraintKind;
        ConstraintTypeReferences = constraintTypeReferences;
        Variance = variance;
    }

    public int Ordinal { get; }

    public TypeParameterOwnerKind OwnerKind => ContainingSymbol switch
    {
        IMethodSymbol => TypeParameterOwnerKind.Method,
        _ => TypeParameterOwnerKind.Type,
    };

    public INamedTypeSymbol? DeclaringTypeParameterOwner =>
        OwnerKind == TypeParameterOwnerKind.Type ? (ContainingSymbol as INamedTypeSymbol) : null;

    public IMethodSymbol? DeclaringMethodParameterOwner =>
        OwnerKind == TypeParameterOwnerKind.Method ? (ContainingSymbol as IMethodSymbol) : null;

    private readonly TypeParameterConstraintKind _declaredConstraintKind;
    public TypeParameterConstraintKind ConstraintKind { get; private set; }

    internal ImmutableArray<SyntaxReference> ConstraintTypeReferences { get; }

    internal ImmutableDictionary<SyntaxReference, INamedTypeSymbol> AssociatedBounds { get; set; } =
        ImmutableDictionary<SyntaxReference, INamedTypeSymbol>.Empty;

    internal bool HasResolvedConstraintTypes => !_constraintTypes.IsDefault;

    public override string MetadataName => Name;

    public SpecialType SpecialType => SpecialType.None;

    public TypeKind TypeKind => TypeKind.TypeParameter;

    public bool IsNamespace => false;

    public bool IsType => true;

    public bool IsReferenceType => (ConstraintKind & TypeParameterConstraintKind.ReferenceType) != 0;

    public bool IsValueType => (ConstraintKind & TypeParameterConstraintKind.ValueType) != 0;

    public INamedTypeSymbol? BaseType => null;

    public ITypeSymbol? OriginalDefinition => this;

    public ImmutableArray<ISymbol> GetMembers() =>
        GetDeclaringCompilation()?.GetFunctionContractMembers(this) ?? [];

    public ImmutableArray<ISymbol> GetMembers(string name) => GetMembers().Where(m => m.Name == name).ToImmutableArray();

    public ITypeSymbol? LookupType(string name) => null;

    public bool IsMemberDefined(string name, out ISymbol? symbol)
    {
        symbol = GetMembers(name).FirstOrDefault();
        return symbol is not null;
    }

    public ImmutableArray<INamedTypeSymbol> Interfaces => GetConstraintInterfaces(includeInherited: false);

    public ImmutableArray<INamedTypeSymbol> AllInterfaces => GetConstraintInterfaces(includeInherited: true);

    public ImmutableArray<ITypeSymbol> ConstraintTypes =>
        _constraintTypes.IsDefault ? ImmutableArray<ITypeSymbol>.Empty : _constraintTypes;

    public VarianceKind Variance { get; }

    internal void SetConstraintTypes(ImmutableArray<ITypeSymbol> constraintTypes)
    {
        _constraintTypes = constraintTypes.IsDefault
            ? ImmutableArray<ITypeSymbol>.Empty
            : constraintTypes;
        ConstraintKind = _declaredConstraintKind;
        if (GetDeclaringCompilation()?.HasNativeSelfContract == true &&
            _constraintTypes.OfType<INamedTypeSymbol>().Any(RuntimeSelfTypes.RequiresStructReceiver))
            ConstraintKind |= TypeParameterConstraintKind.ValueType;
    }

    public override void Accept(SymbolVisitor visitor)
    {
        visitor.DefaultVisit(this);
    }

    public override TResult Accept<TResult>(SymbolVisitor<TResult> visitor)
    {
        return visitor.DefaultVisit(this);
    }

    private ImmutableArray<INamedTypeSymbol> GetConstraintInterfaces(bool includeInherited)
    {
        var builder = ImmutableArray.CreateBuilder<INamedTypeSymbol>();
        var seen = new HashSet<INamedTypeSymbol>(SymbolEqualityComparer.Default);

        foreach (var constraint in ConstraintTypes)
        {
            if (constraint is not INamedTypeSymbol named || named.TypeKind != TypeKind.Interface)
                continue;

            AddInterface(named, includeInherited, builder, seen);
        }

        return builder.ToImmutable();
    }

    private static void AddInterface(
        INamedTypeSymbol interfaceSymbol,
        bool includeInherited,
        ImmutableArray<INamedTypeSymbol>.Builder builder,
        HashSet<INamedTypeSymbol> seen)
    {
        if (!seen.Add(interfaceSymbol))
            return;

        builder.Add(interfaceSymbol);

        if (!includeInherited)
            return;

        foreach (var inherited in interfaceSymbol.AllInterfaces)
            if (seen.Add(inherited))
                builder.Add(inherited);
    }
}
