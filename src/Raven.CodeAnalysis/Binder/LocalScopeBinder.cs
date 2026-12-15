using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class LocalScopeBinder(Binder parent) : Binder(parent)
{
    internal override SymbolInfo BindIdentifierReference(IdentifierNameSyntax node)
        => ParentBinder?.BindIdentifierReference(node) ?? default;

    internal override SymbolInfo BindMemberAccessReference(MemberAccessExpressionSyntax node)
        => ParentBinder?.BindMemberAccessReference(node) ?? default;

    internal override SymbolInfo BindMemberBindingReference(MemberBindingExpressionSyntax node)
        => ParentBinder?.BindMemberBindingReference(node) ?? default;

    internal override SymbolInfo BindInvocationReference(InvocationExpressionSyntax node)
        => ParentBinder?.BindInvocationReference(node) ?? default;

    public override BoundNode GetOrBindForSemanticQuery(SyntaxNode node)
        => ParentBinder?.GetOrBindForSemanticQuery(node) ?? base.GetOrBindForSemanticQuery(node);
}
