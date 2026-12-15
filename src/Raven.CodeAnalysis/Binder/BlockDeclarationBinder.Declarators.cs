using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract BoundVariableDeclarator BindLocalDeclaration(VariableDeclaratorSyntax variableDeclarator, bool declarationOnly = false);
    protected abstract BoundStatement BindDiscardDeclarator(VariableDeclaratorSyntax variableDeclarator, bool isUseDeclaration);

    protected LocalSymbol BindDeclaredLocalSymbol(VariableDeclaratorSyntax variableDeclarator)
    {
        EnsurePrecedingStatementDeclarations(variableDeclarator);
        return BindLocalDeclaration(variableDeclarator, declarationOnly: true).Local;
    }

    protected virtual void DeclareVariable(VariableDeclaratorSyntax declarator, bool precedingReady)
    {
        if (TryDeclareLocalSymbolShallow(declarator, allowInitializerBinding: false, ensurePrecedingDeclarations: !precedingReady) is null)
            _ = BindLocalDeclaration(declarator, declarationOnly: true);
    }

    protected virtual void BindInferredLocals(LocalDeclarationStatementSyntax statement)
        => BindLocalDeclarationStatement(statement);

    protected BoundStatement BindLocalDeclarationStatement(LocalDeclarationStatementSyntax statement)
        => BindVariables(statement.Declaration, isUse: false);

    protected BoundStatement BindUseDeclarationCore(VariableDeclarationSyntax declaration)
        => BindVariables(declaration, isUse: true);

    private BoundStatement BindVariables(VariableDeclarationSyntax declaration, bool isUse)
    {
        var nodes = declaration.Declarators;
        if ((isUse || declaration.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword) &&
            nodes.Count > 0 && IsDiscardDeclarator(nodes[0]))
        {
            return BindDiscardDeclarator(nodes[0], isUse);
        }

        var bound = ImmutableArray.CreateBuilder<BoundVariableDeclarator>(nodes.Count);
        foreach (var node in nodes)
            bound.Add(BindLocalDeclaration(node));

        return new BoundLocalDeclarationStatement(bound.MoveToImmutable(), isUse);
    }
}
