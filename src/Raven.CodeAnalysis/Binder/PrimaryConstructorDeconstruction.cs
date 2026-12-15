using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PrimaryConstructorTypeResolver
{
    TypeSymbol ResolveParameterType(TypeSyntax? syntax);
}

internal static class PrimaryConstructorDeconstruction
{
    internal static ImmutableArray<TypeSymbol> GetElementTypes(PrimaryConstructorTypeResolver resolver, TypeSymbol input)
    {
        foreach (var reference in input.GetNonNullableType().DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not TypeDeclarationSyntax { ParameterList: { } list } declaration)
                continue;

            var isRecord = declaration is RecordDeclarationSyntax ||
                declaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.RecordKeyword);
            var parameters = list.Parameters;
            var types = ImmutableArray.CreateBuilder<TypeSymbol>(parameters.Count);
            foreach (var parameter in parameters)
            {
                if (ParameterSyntaxUtilities.GetRefKind(parameter) != RefKind.None)
                    continue;

                if (!isRecord && (parameter.BindingKeyword.Kind is not SyntaxKind.ValKeyword and not SyntaxKind.VarKeyword ||
                    parameter.AccessibilityKeyword.Kind == SyntaxKind.PrivateKeyword))
                    continue;

                types.Add(resolver.ResolveParameterType(parameter.TypeAnnotation?.Type));
            }

            return types.DrainToImmutable();
        }

        return ImmutableArray<TypeSymbol>.Empty;
    }
}
