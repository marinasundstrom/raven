using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class PropertyDeclarationFacts
{
    internal static bool HasExplicitType(BasePropertyDeclarationSyntax declaration)
        => !declaration.Type.ColonToken.IsMissing &&
            declaration.Type.Type is not IdentifierNameSyntax { Identifier.IsMissing: true };

    internal static bool UsesField(PropertyDeclarationSyntax declaration)
    {
        if (declaration.AccessorList is not { } list)
            return false;

        foreach (var accessor in list.Accessors)
        {
            if (ContainsField(accessor.Body) || ContainsField(accessor.ExpressionBody?.Expression))
                return true;
        }

        return false;
    }

    private static bool ContainsField(SyntaxNode? body)
    {
        if (body is null)
            return false;

        foreach (var node in body.DescendantNodesAndSelf())
            if (node is IdentifierNameSyntax { Identifier.Text: "field" })
                return true;

        return false;
    }
}
