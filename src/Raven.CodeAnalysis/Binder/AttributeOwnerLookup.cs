using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class AttributeOwnerLookup
{
    internal static MethodSymbol? ResolvePrimaryConstructor(TypeDeclarationSyntax declaration, Binder currentBinder)
    {
        if (currentBinder.BindDeclaredSymbol(declaration) is not NamedTypeSymbol type)
            return null;

        foreach (var member in type.GetMembers())
        {
            if (member is not MethodSymbol { MethodKind: MethodKind.Constructor } constructor)
                continue;

            foreach (var reference in constructor.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() == declaration)
                    return constructor;
            }
        }

        return null;
    }

    internal static bool HasExplicitAttributeTarget(AttributeListSyntax attributeList, string targetName)
        => string.Equals(
            attributeList.Target?.Identifier.ValueText,
            targetName,
            StringComparison.OrdinalIgnoreCase);
}
