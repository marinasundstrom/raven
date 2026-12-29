using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : BlockSymbolServices
{
    Binder BlockSymbolServices.Scope => this;

    void BlockSymbolServices.EnsurePreceding(SyntaxNode node) => EnsurePrecedingStatementDeclarations(node);

    bool BlockSymbolServices.AllowsDiscard(VariableDeclarationSyntax declaration) => AllowsDiscard(declaration);

    LocalSymbol BlockSymbolServices.Local(VariableDeclaratorSyntax variable) => BindDeclaredLocalSymbol(variable);

    LocalSymbol? BlockSymbolServices.BoundLocal(SingleVariableDesignationSyntax designation)
        => (TryGetCachedBoundNode(designation) as BoundSingleVariableDesignator)?.Local;

    LocalSymbol? BlockSymbolServices.BindLocal(SingleVariableDesignationSyntax designation)
        => BindSingleVariableDesignation(designation)?.Local;

    Symbol BlockSymbolServices.LocalType(BaseTypeDeclarationSyntax declaration)
        => RequiredSemanticModel.EnsureLocalTypeDeclarationBound(declaration, this);

    LabelSymbol BlockSymbolServices.Label(LabeledStatementSyntax statement) => DeclareLabelSymbol(statement);

    Symbol? BlockSymbolServices.OtherDeclaration(SyntaxNode node) => base.BindDeclaredSymbol(node);

    SymbolInfo BlockSymbolServices.OtherReference(SyntaxNode node) => base.BindReferencedSymbol(node);

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        using var _ = EnterSemanticQueryScope();
        return BlockSymbolBinding.Declared(this, node);
    }

    public override SymbolInfo BindReferencedSymbol(SyntaxNode node)
    {
        using var _ = EnterSemanticQueryScope();
        return BlockSymbolBinding.Referenced(this, node);
    }

    internal override SymbolInfo BindIdentifierReference(IdentifierNameSyntax node)
    {
        return BindIdentifierName(node, allowEventAccess: BlockSymbolBinding.IsEventTarget(node)).GetSymbolInfo();
    }

    internal override SymbolInfo BindInvocationReference(InvocationExpressionSyntax node)
    {
        return BindInvocationExpressionCore(node).GetSymbolInfo();
    }

    internal override SymbolInfo BindMemberAccessReference(MemberAccessExpressionSyntax node)
    {
        return BindMemberAccessExpression(node, allowEventAccess: BlockSymbolBinding.IsEventTarget(node)).GetSymbolInfo();
    }

    internal override SymbolInfo BindMemberBindingReference(MemberBindingExpressionSyntax node)
    {
        return BindMemberBindingExpression(node, allowEventAccess: BlockSymbolBinding.IsEventTarget(node)).GetSymbolInfo();
    }
}
