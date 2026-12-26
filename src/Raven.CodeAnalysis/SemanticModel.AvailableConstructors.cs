using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal void AddAvailableImplicitDefaultConstructor(NamedTypeSymbol type)
    {
        if (type is not SourceNamedTypeSymbol sourceType ||
            sourceType is UnionSymbol ||
            sourceType.TypeKind == TypeKind.Interface ||
            sourceType.IsStatic ||
            sourceType.HasPrimaryConstructorSyntax)
        {
            return;
        }

        if (sourceType.GetDeclaredMembersWithoutEnsuring(".ctor").Any(static member => member is MethodSymbol { IsStatic: false }))
            return;

        foreach (var reference in sourceType.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is TypeDeclarationSyntax declaration &&
                ConstructorDeclarationFacts.Declares(declaration, isStatic: false))
                return;
        }

        var location = sourceType.Locations.FirstOrDefault() ?? Location.None;
        var syntaxReference = sourceType.DeclaringSyntaxReferences.FirstOrDefault();
        var references = syntaxReference is null ? Array.Empty<SyntaxReference>() : [syntaxReference];

        _ = new SourceMethodSymbol(
            ".ctor",
            Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            sourceType,
            sourceType,
            sourceType.ContainingNamespace?.AsSourceNamespace(),
            [location],
            references,
            isStatic: false,
            methodKind: MethodKind.Constructor,
            declaredAccessibility: Accessibility.Public);
    }

    private void AddAvailableStandardUnionConstructors(NamedTypeSymbol unionType, Action<MethodSymbol?> addIfNotPresent)
    {
        var declaration = unionType.DeclaringSyntaxReferences
            .Select(static reference => reference.GetSyntax())
            .OfType<UnionDeclarationSyntax>()
            .FirstOrDefault();
        if (declaration?.MemberTypes is not { } memberTypes)
            return;

        var unitType = Compilation.GetSpecialType(SpecialType.System_Unit);
        var namespaceSymbol = unionType.ContainingNamespace;

        foreach (var memberTypeSyntax in memberTypes.Types)
        {
            if (!TryResolveStandardUnionMemberTypeSyntax(memberTypeSyntax, out var memberType))
                continue;

            var location = memberTypeSyntax.GetLocation();
            var constructor = new SourceMethodSymbol(
                ".ctor",
                unitType,
                ImmutableArray<SourceParameterSymbol>.Empty,
                unionType,
                unionType,
                namespaceSymbol,
                [location],
                Array.Empty<SyntaxReference>(),
                isStatic: false,
                methodKind: MethodKind.Constructor,
                declaredAccessibility: Accessibility.Public);

            var parameter = new SourceParameterSymbol(
                "value",
                memberType,
                constructor,
                unionType,
                namespaceSymbol,
                [location],
                Array.Empty<SyntaxReference>());

            constructor.SetParameters([parameter]);
            addIfNotPresent(constructor);
        }

        bool TryResolveStandardUnionMemberTypeSyntax(TypeSyntax memberTypeSyntax, out TypeSymbol memberType)
        {
            if (memberTypeSyntax is IdentifierNameSyntax identifier)
            {
                var parameters = unionType.TypeParameters;
                var arguments = unionType.TypeArguments;
                if (!parameters.IsDefaultOrEmpty && !arguments.IsDefaultOrEmpty && parameters.Length == arguments.Length)
                {
                    var name = identifier.Identifier.ValueText;
                    for (var i = 0; i < parameters.Length; i++)
                    {
                        if (string.Equals(parameters[i].Name, name, StringComparison.Ordinal))
                        {
                            memberType = arguments[i];
                            return true;
                        }
                    }
                }
            }

            return TryResolveAvailableTypeSyntax(memberTypeSyntax, out memberType);
        }
    }
}
