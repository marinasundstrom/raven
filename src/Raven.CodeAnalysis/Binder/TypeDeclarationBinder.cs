using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract class TypeDeclarationBinder(Binder parent, NamedTypeSymbol containingType, SyntaxNode syntax) : Binder(parent)
{
    internal readonly record struct NominalTypeShape(
        NamedTypeSymbol? BaseType,
        ImmutableArray<NamedTypeSymbol> Interfaces);

    protected SyntaxNode Syntax { get; } = syntax;

    public override NamedTypeSymbol ContainingSymbol { get; } = containingType;

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
        => TypeScopeLookup.Members(this, ContainingSymbol, name, includeParent: true);

    public override TypeSymbol? LookupType(string name)
        => TypeScopeLookup.LocalType(ContainingSymbol, name)
            ?? (TypeParameterScope.BlocksContainingParameters(ContainingSymbol) ? null : base.LookupType(name));

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        return node == Syntax ? ContainingSymbol : base.BindDeclaredSymbol(node);
    }

    internal NominalTypeShape BindNominalTypeShape(
        TypeDeclarationSyntax declaration,
        NamedTypeSymbol? defaultBaseType,
        ImmutableArray<NamedTypeSymbol> defaultInterfaces)
    {
        EnsureTypeParameterConstraintTypesResolved(ContainingSymbol.TypeParameters);
        var native = Compilation.Options.TargetPlatform == TargetPlatform.NeoCLR;
        var associatedBindings = native ? declaration.Members.OfType<AssociatedTypeMemberSyntax>().ToArray() : [];
        var usedBindings = associatedBindings.Length > 0 ? new HashSet<AssociatedTypeMemberSyntax>() : null;
        var typeName = ContainingSymbol.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        TypeMemberBinder.ValidateTypeParameterConstraintAccessibility(
            ContainingSymbol.TypeParameters,
            ContainingSymbol.DeclaredAccessibility,
            ContainingSymbol.ContainingType,
            "type",
            typeName,
            Diagnostics);

        var baseType = defaultBaseType;
        var interfaces = defaultInterfaces;
        var baseTypes = GetBaseList(declaration)?.Types ?? default;
        var isStructLike = IsStructLikeNominalType(declaration);

        if (baseTypes.Count > 0)
        {
            var resolvedInterfaces = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
            for (var index = 0; index < baseTypes.Count; index++)
            {
                var baseTypeSyntax = baseTypes[index];
                var resolved = ResolveBase(baseTypeSyntax.Type, native, associatedBindings, usedBindings);
                if (resolved is null)
                    continue;

                // Implemented interfaces need not be as visible as a concrete type.
                // Interface inheritance and class inheritance still expose their bases.
                if (resolved.TypeKind != TypeKind.Interface || ContainingSymbol.TypeKind == TypeKind.Interface)
                {
                    TypeMemberBinder.ValidateTypeAccessibility(
                        resolved,
                        ContainingSymbol.DeclaredAccessibility,
                        ContainingSymbol.ContainingType,
                        "type",
                        typeName,
                        resolved.TypeKind == TypeKind.Interface ? "base interface" : "base",
                        Diagnostics,
                        baseTypeSyntax.Type.GetLocation());
                }

                if (resolved.ConstructedFrom is NamedTypeSymbol genericDefinition &&
                    !SymbolEqualityComparer.Default.Equals(genericDefinition, resolved) &&
                    !resolved.TypeArguments.IsDefaultOrEmpty)
                {
                    var typeArgumentSyntax = GetRightmostTypeArgumentList(baseTypeSyntax.Type);
                    ValidateTypeArgumentConstraints(
                        genericDefinition,
                        resolved.TypeArguments,
                        i => GetTypeArgumentLocation(typeArgumentSyntax, baseTypeSyntax.Type.GetLocation(), i));
                }

                if (resolved.TypeKind == TypeKind.Interface)
                {
                    resolvedInterfaces.Add(resolved);
                    ReportInvalidInheritedInterfaceType(declaration, baseTypeSyntax, resolved);
                    continue;
                }

                // Classes and record classes can have one non-interface base type in the first slot.
                // Structs/record structs only support interfaces in the base list.
                if (!isStructLike && index == 0)
                    baseType = resolved;
            }

            if (resolvedInterfaces.Count > 0)
                interfaces = MergeInterfaceSets(interfaces, resolvedInterfaces.DrainToImmutable());

            ReportInvalidInheritedBaseType(declaration, baseTypes[0], baseType);
        }

        ReportUnusedAssociatedBindings(associatedBindings, usedBindings);
        return new NominalTypeShape(baseType, interfaces);
    }

    internal NamedTypeSymbol? ResolveBase(TypeSyntax syntax, bool native,
        AssociatedTypeMemberSyntax[] bindings, HashSet<AssociatedTypeMemberSyntax>? used)
    {
        if (native && OpenAssociatedInterface(syntax) is { } requirement)
            return BindAssociatedInterface(requirement, syntax, bindings, used);

        return TryBindNamedTypeFromTypeSyntax(syntax, out var resolved, reportDiagnostics: true) ? resolved : null;
    }

    internal void ReportUnusedAssociatedBindings(AssociatedTypeMemberSyntax[] bindings, HashSet<AssociatedTypeMemberSyntax>? used)
    {
        if (used is null)
            return;

        foreach (var binding in bindings)
        {
            if (!used.Contains(binding))
                Diagnostics.ReportInvalidAssociatedMember($"No matching interface requirement for binding '{binding.Name}'.", binding.Name.GetLocation());
        }
    }

    private NamedTypeSymbol? OpenAssociatedInterface(TypeSyntax syntax)
    {
        if (syntax is not (IdentifierNameSyntax or QualifiedNameSyntax { Right: IdentifierNameSyntax }))
            return null;
        var parts = syntax.DescendantTokens().Select(t => t.ValueText).Where(t => t != ".").ToArray();
        var scopes = GetImportedScopesForTypeResolution();
        if (LookupNamedTypeByParts(parts, scopes, 0).Definition is not null)
            return null;
        for (int arity = 1; arity <= 2; arity++)
            if (LookupNamedTypeByParts(parts, scopes, arity).Definition is { TypeKind: TypeKind.Interface } owner &&
                !AssociatedTypeBinding.DeclarationNames(owner).IsEmpty)
                return owner;
        return null;
    }

    private NamedTypeSymbol? BindAssociatedInterface(NamedTypeSymbol owner, TypeSyntax baseSyntax,
        AssociatedTypeMemberSyntax[] bindings, HashSet<AssociatedTypeMemberSyntax>? used)
    {
        var targets = new List<TypeSymbol>();
        foreach (var member in AssociatedTypeBinding.DeclarationNames(owner))
        {
            var target = BindMember(member);
            if (target is null) return null;
            targets.Add(target);
        }
        return (NamedTypeSymbol)owner.Construct(targets.ToArray());

        TypeSymbol? BindMember(string member)
        {
            var matches = bindings.Where(b => b.Name switch
            {
                IdentifierNameSyntax id => id.Identifier.ValueText == member,
                AssociatedTypeSyntax qualified => qualified.Member.ValueText == member &&
                    SymbolEqualityComparer.Default.Equals(OpenAssociatedInterface(qualified.Receiver), owner),
                _ => false
            }).ToArray();
            if (matches.Length != 1 || matches[0].Target is null)
            {
                foreach (var match in matches)
                    used!.Add(match);
                var reason = matches.Length > 1 ? "Multiple bindings" : "Missing binding";
                Diagnostics.ReportInvalidAssociatedMember($"{reason} for {owner.Name}::{member}.", baseSyntax.GetLocation());
                return null;
            }
            var binding = matches[0];
            if (!used!.Add(binding))
            {
                Diagnostics.ReportInvalidAssociatedMember($"Ambiguous binding '{member}'. Qualify the declaring interface.", binding.Name.GetLocation());
                return null;
            }
            var target = BindTypeSyntax(binding.Target!);
            if (!target.Success)
            {
                ReportResolveTypeResultDiagnostics(target, binding.Target!);
                return null;
            }
            return target.ResolvedType;
        }
    }

    private static SeparatedSyntaxList<TypeArgumentSyntax> GetRightmostTypeArgumentList(TypeSyntax syntax)
    {
        return syntax switch
        {
            GenericNameSyntax generic => generic.TypeArgumentList.Arguments,
            QualifiedNameSyntax qualified => GetRightmostTypeArgumentList(qualified.Right),
            _ => default,
        };
    }

    private void ReportInvalidInheritedBaseType(TypeDeclarationSyntax declaration, BaseTypeSyntax syntax, NamedTypeSymbol? baseType)
    {
        if (baseType is null)
            return;

        if (baseType.IsStatic)
        {
            Diagnostics.ReportStaticTypeCannotBeInherited(
                baseType.Name,
                syntax.GetLocation());
            return;
        }

        if (baseType.IsSealedHierarchy)
            SealedHierarchyBinding.ValidateInheritance(baseType, ContainingSymbol, declaration, syntax, Diagnostics);
        else if (baseType.IsClosed)
            Diagnostics.ReportCannotInheritFromClosedType(baseType.Name, syntax.GetLocation());
    }

    internal void ReportInvalidInheritedInterfaceType(
        BaseTypeDeclarationSyntax declaration,
        BaseTypeSyntax baseTypeSyntax,
        NamedTypeSymbol interfaceType)
    {
        if (interfaceType.IsSealedHierarchy)
            SealedHierarchyBinding.ValidateInheritance(interfaceType, ContainingSymbol, declaration, baseTypeSyntax, Diagnostics);
    }

    private static BaseListSyntax? GetBaseList(TypeDeclarationSyntax declaration)
        => declaration switch
        {
            ClassDeclarationSyntax classDeclaration => classDeclaration.BaseList,
            RecordDeclarationSyntax recordDeclaration => recordDeclaration.BaseList,
            StructDeclarationSyntax structDeclaration => structDeclaration.BaseList,
            _ => null
        };

    private static bool IsStructLikeNominalType(TypeDeclarationSyntax declaration)
        => declaration is StructDeclarationSyntax ||
           declaration is RecordDeclarationSyntax { ClassOrStructKeyword.Kind: SyntaxKind.StructKeyword };

    internal static ImmutableArray<NamedTypeSymbol> MergeInterfaceSets(
        ImmutableArray<NamedTypeSymbol> existing,
        ImmutableArray<NamedTypeSymbol> additional)
    {
        if (existing.IsDefaultOrEmpty)
            return additional;

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        var seen = new HashSet<NamedTypeSymbol>(SymbolEqualityComparer.Default);
        foreach (var type in existing)
            if (seen.Add(type))
                builder.Add(type);

        foreach (var type in additional)
            if (seen.Add(type))
                builder.Add(type);

        return builder.DrainToImmutable();
    }
}
