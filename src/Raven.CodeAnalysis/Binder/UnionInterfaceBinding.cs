using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class UnionInterfaceBinding
{
    internal static ImmutableArray<NamedTypeSymbol> Resolve(
        UnionDeclarationSyntax declaration,
        UnionDeclarationBinder binder)
    {
        var bindings = declaration.Members.OfType<AssociatedTypeMemberSyntax>().ToArray();
        var target = binder.Compilation.Options.TargetPlatform;
        AssociatedTypeBinding.ValidateMembers(bindings, target, binder.Diagnostics);
        var native = target == TargetPlatform.NeoCLR;
        var used = native && bindings.Length > 0 ? new HashSet<AssociatedTypeMemberSyntax>() : null;
        if (declaration.BaseList is not { } bases)
        {
            binder.ReportUnusedAssociatedBindings(bindings, used);
            return ImmutableArray<NamedTypeSymbol>.Empty;
        }

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();
        foreach (var baseTypeSyntax in bases.Types)
        {
            var resolved = binder.ResolveBase(baseTypeSyntax.Type, native, bindings, used);
            if (resolved is null)
                continue;

            if (resolved.TypeKind != TypeKind.Interface)
            {
                binder.Diagnostics.ReportUnionBaseTypeMustBeInterface(
                    declaration.Identifier.ValueText,
                    resolved.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    baseTypeSyntax.GetLocation());
                continue;
            }

            binder.ReportInvalidInheritedInterfaceType(declaration, baseTypeSyntax, resolved);
            builder.Add(resolved);
        }

        binder.ReportUnusedAssociatedBindings(bindings, used);
        return builder.DrainToImmutable();
    }
}
