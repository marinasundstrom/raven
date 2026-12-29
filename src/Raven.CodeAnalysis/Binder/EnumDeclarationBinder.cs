using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class EnumDeclarationBinder : TypeDeclarationBinder
{
    public override ISymbol? BindDeclaredSymbol(SyntaxNode node)
    {
        if (node is EnumMemberDeclarationSyntax member && member.Parent == Syntax)
            return ((INamedTypeSymbol)ContainingSymbol!).GetMembers(member.Identifier.ValueText).OfType<IFieldSymbol>().FirstOrDefault();

        return base.BindDeclaredSymbol(node);
    }

    public EnumDeclarationBinder(Binder parent, INamedTypeSymbol containingType, EnumDeclarationSyntax syntax)
        : base(parent, containingType, syntax)
    {
    }
}
