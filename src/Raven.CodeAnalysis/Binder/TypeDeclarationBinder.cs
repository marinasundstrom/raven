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
                if (!TryBindNamedTypeFromTypeSyntax(baseTypeSyntax.Type, out var resolved, reportDiagnostics: true) || resolved is null)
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

        return new NominalTypeShape(baseType, interfaces);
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
