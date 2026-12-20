using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface DefaultConstructorModel
{
    SourceNamedTypeSymbol GetDeclaredTypeSymbolForDeclaration(SyntaxNode node);
}

internal interface DefaultConstructorServices : IntrinsicTypeServices
{
    DefaultConstructorModel? GetConstructorModel(SyntaxTree tree);
}

public partial class Compilation
{
    internal void EnsureDefaultConstructorsDeclared(DefaultConstructorServices services)
    {
        var hasInstanceConstructor = new Dictionary<SourceNamedTypeSymbol, bool>(SymbolEqualityComparer.Default);
        foreach (var tree in SyntaxTrees)
        {
            if (services.GetConstructorModel(tree) is not { } model || tree.GetRoot() is not CompilationUnitSyntax root)
                continue;

            foreach (var node in root.DescendantNodes())
            {
                if (node is not TypeDeclarationSyntax declaration ||
                    declaration is not (ClassDeclarationSyntax or StructDeclarationSyntax or RecordDeclarationSyntax) ||
                    declaration.Parent is TypeDeclarationStatementSyntax ||
                    declaration.FirstAncestorOrSelf<UnionDeclarationSyntax>() is not null)
                    continue;

                var type = model.GetDeclaredTypeSymbolForDeclaration(declaration);
                if (type.IsStatic || type is UnionSymbol ||
                    hasInstanceConstructor.TryGetValue(type, out var declared) && declared)
                    continue;

                hasInstanceConstructor[type] = ConstructorDeclarationFacts.Declares(declaration, isStatic: false);
            }
        }

        NamedTypeSymbol? unit = null;
        foreach (var (type, declared) in hasInstanceConstructor)
        {
            if (declared && type.TypeKind != TypeKind.Struct)
                continue;

            if (type.GetDeclaredMembersWithoutEnsuring(".ctor").Any(static member =>
                member is MethodSymbol { MethodKind: MethodKind.Constructor, IsStatic: false, Parameters.Length: 0 }))
                continue;

            if (declared)
            {
                // Parameterized structs retain the zero-initializing value constructor.
                _ = new SynthesizedDefaultValueTypeConstructorSymbol(type, services);
                continue;
            }

            var location = type.Locations.FirstOrDefault() ?? Location.None;
            var reference = type.DeclaringSyntaxReferences.FirstOrDefault();
            unit ??= services.GetSpecialType(SpecialType.System_Unit);
            _ = new SourceMethodSymbol(".ctor", unit, ImmutableArray<SourceParameterSymbol>.Empty,
                type, type, type.ContainingNamespace?.AsSourceNamespace(), [location],
                reference is null ? [] : [reference], isStatic: false,
                methodKind: MethodKind.Constructor, declaredAccessibility: Accessibility.Public);
        }
    }
}

internal static class ConstructorDeclarationFacts
{
    internal static bool Declares(TypeDeclarationSyntax declaration, bool isStatic)
    {
        if (!isStatic && declaration.ParameterList is not null)
            return true;

        foreach (var member in declaration.Members)
        {
            if (member is ConstructorDeclarationSyntax constructor &&
                constructor.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword) == isStatic)
                return true;
            if (member is ParameterlessConstructorDeclarationSyntax initializer &&
                initializer.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword) == isStatic)
                return true;
        }

        return false;
    }
}
