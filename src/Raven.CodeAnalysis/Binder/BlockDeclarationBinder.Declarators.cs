using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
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
        var allowsDiscard = AllowsDiscard(declaration);
        if (nodes.Count == 1)
            return BindSingleDeclarator(nodes[0], declaration, isUse, allowsDiscard);

        if (allowsDiscard)
        {
            foreach (var node in nodes)
            {
                if (IsDiscardDeclarator(node))
                    return BindMixedDeclaration(declaration, isUse);
            }
        }

        var bound = ImmutableArray.CreateBuilder<BoundVariableDeclarator>(nodes.Count);
        foreach (var node in nodes)
            bound.Add(BindLocalDeclaration(node));

        return new BoundLocalDeclarationStatement(bound.MoveToImmutable(), isUse);
    }

    private BoundStatement BindMixedDeclaration(VariableDeclarationSyntax declaration, bool isUse)
    {
        var nodes = declaration.Declarators;
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(nodes.Count);
        foreach (var node in nodes)
            statements.Add(BindSingleDeclarator(node, declaration, isUse, allowsDiscard: true));

        return new BoundBlockStatement(statements.MoveToImmutable(), introduceILScope: false);
    }

    private BoundStatement BindSingleDeclarator(VariableDeclaratorSyntax syntax, VariableDeclarationSyntax declaration,
        bool isUse, bool allowsDiscard)
    {
        if (!allowsDiscard || !IsDiscardDeclarator(syntax))
            return new BoundLocalDeclarationStatement(ImmutableArray.Create(BindLocalDeclaration(syntax)), isUse);

        if (syntax.Initializer is not { Value: var initializer })
        {
            _diagnostics.ReportLocalVariableMustBeInitialized("_", syntax.Identifier.GetLocation());
            var unit = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
            return new BoundExpressionStatement(new BoundUnitExpression(unit));
        }

        BoundExpression value;
        if (syntax.TypeAnnotation is null)
        {
            value = BindLocalValue(initializer, null);
            CacheBoundNode(initializer, value);
        }
        else
            value = BindLocalInitializer(syntax, declaration, discard: true).Initializer;

        if (isUse)
            _diagnostics.ReportDiscardExpressionNotAllowed(syntax.Identifier.GetLocation());

        return new BoundExpressionStatement(value);
    }
}
