using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class EnumDeclarationBinder(Binder parent, NamedTypeSymbol containingType, EnumDeclarationSyntax syntax)
    : TypeDeclarationBinder(parent, containingType, syntax)
{
    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        if (node is EnumMemberDeclarationSyntax member && member.Parent == Syntax)
            return ContainingSymbol.GetMembers(member.Identifier.ValueText).OfType<FieldSymbol>().FirstOrDefault();

        return base.BindDeclaredSymbol(node);
    }
}
