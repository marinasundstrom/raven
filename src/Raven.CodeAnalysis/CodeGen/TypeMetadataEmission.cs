using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TypeMetadataEmission
{
    internal static NamedTypeSymbol? Owner(NamedTypeSymbol type) =>
        type is UnionCaseTypeSymbol { IsUnionCase: true } unionCase
            ? unionCase.MetadataContainingType
            : type.ContainingType;

    internal static string NestedName(NamedTypeSymbol type) =>
        type.Arity > 0 ? $"{type.Name}`{type.Arity}" : type.Name;

    internal static bool ShouldHoist(NamedTypeSymbol type) =>
        type.ContainingType is { IsSealedHierarchy: true, IsGenericType: true } owner &&
        SealedHierarchyBinding.IsDirectSubtype(owner, type);

    internal static string Name(NamedTypeSymbol type) =>
        ShouldHoist(type) ? HoistedName(type) : type.ToFullyQualifiedMetadataName();

    internal static string HoistedName(NamedTypeSymbol type)
    {
        // Keep the entire owner path when moving the case to module scope.
        var owner = type.ContainingType!.ToFullyQualifiedMetadataName().Replace('+', '_').Replace('`', '_');
        var name = type.MetadataName;
        var local = name.Substring(name.LastIndexOf('+') + 1).Replace('`', '_');
        return $"{owner}__{local}";
    }

    internal static TypeAttributes TopLevelVisibility(NamedTypeSymbol type) =>
        type.DeclaredAccessibility == Accessibility.Public ? TypeAttributes.Public : TypeAttributes.NotPublic;

    internal static TypeAttributes Visibility(NamedTypeSymbol type)
    {
        if (type.ContainingType is null)
            return TopLevelVisibility(type);

        return type.DeclaredAccessibility switch
        {
            Accessibility.Public => TypeAttributes.NestedPublic,
            Accessibility.ProtectedAndProtected => TypeAttributes.NestedFamily,
            Accessibility.Internal => TypeAttributes.NestedAssembly,
            Accessibility.ProtectedOrInternal => TypeAttributes.NestedFamORAssem,
            Accessibility.ProtectedAndInternal => TypeAttributes.NestedFamANDAssem,
            _ => TypeAttributes.NestedPrivate
        };
    }
}
