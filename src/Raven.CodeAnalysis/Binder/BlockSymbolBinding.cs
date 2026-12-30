using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface BlockSymbolServices
{
    Binder Scope { get; }
    void EnsurePreceding(SyntaxNode node);
    bool AllowsDiscard(VariableDeclarationSyntax declaration);
    LocalSymbol Local(VariableDeclaratorSyntax variable);
    LocalSymbol? BoundLocal(SingleVariableDesignationSyntax designation);
    LocalSymbol? BindLocal(SingleVariableDesignationSyntax designation);
    Symbol LocalType(BaseTypeDeclarationSyntax declaration);
    LabelSymbol Label(LabeledStatementSyntax statement);
    Symbol? OtherDeclaration(SyntaxNode node);
    SymbolInfo OtherReference(SyntaxNode node);
}

internal static class BlockSymbolBinding
{
    internal static Symbol? Declared(BlockSymbolServices host, SyntaxNode node) => node switch
    {
        VariableDeclaratorSyntax { Identifier: { Text: "_", IsMissing: false }, Parent: VariableDeclarationSyntax declaration }
            when host.AllowsDiscard(declaration) => null,
        VariableDeclaratorSyntax variable => host.Local(variable),
        CompilationUnitSyntax unit => CompilationSymbol(host.Scope.Compilation, unit),
        SingleVariableDesignationSyntax designation => PatternLocal(host, designation),
        FunctionStatementSyntax function => host.Scope.BindFunction(function).Method,
        BaseTypeDeclarationSyntax { Parent: TypeDeclarationStatementSyntax } type => host.LocalType(type),
        LabeledStatementSyntax label => host.Label(label),
        _ => host.OtherDeclaration(node)
    };

    private static Symbol CompilationSymbol(Compilation compilation, CompilationUnitSyntax unit)
    {
        if (compilation.GetEntryPoint() is { IsImplicitlyDeclared: true } entry &&
            entry.DeclaringSyntaxReferences is [var first, ..] && first.GetSyntax() == unit)
            return entry;

        return compilation.SourceGlobalNamespace;
    }

    private static LocalSymbol? PatternLocal(BlockSymbolServices host, SingleVariableDesignationSyntax designation)
    {
        if (BlockDeclarationSyntax.IsExistingTarget(designation))
            return null;

        host.EnsurePreceding(designation);
        if (host.BoundLocal(designation) is { } local)
            return local;

        if (BlockDeclarationSyntax.GetBindingOwner(designation) is not { } owner)
            return host.BindLocal(designation);

        host.Scope.GetOrBind(owner);
        return host.BoundLocal(designation);
    }

    internal static SymbolInfo Referenced(BlockSymbolServices host, SyntaxNode node)
    {
        host.EnsurePreceding(node);
        var scope = host.Scope;
        return node switch
        {
            IdentifierNameSyntax identifier => scope.BindIdentifierReference(identifier),
            InvocationExpressionSyntax invocation => scope.BindInvocationReference(invocation),
            MemberAccessExpressionSyntax access => scope.BindMemberAccessReference(access),
            MemberBindingExpressionSyntax binding => scope.BindMemberBindingReference(binding),
            ExpressionSyntax expression => scope.BindExpression(expression).GetSymbolInfo(),
            ExpressionStatementSyntax statement => scope.BindStatement(statement).GetSymbolInfo(),
            _ => host.OtherReference(node)
        };
    }

    internal static bool IsEventTarget(SyntaxNode node)
    {
        while (node.Parent is { } parent)
        {
            switch (parent)
            {
                case AssignmentStatementSyntax statement when IsTarget(node, statement.Left, statement.OperatorToken.Kind):
                case AssignmentExpressionSyntax expression when IsTarget(node, expression.Left, expression.OperatorToken.Kind):
                    return true;
            }
            node = parent;
        }
        return false;
    }

    private static bool IsTarget(SyntaxNode node, SyntaxNode left, SyntaxKind kind) =>
        kind is SyntaxKind.PlusEqualsToken or SyntaxKind.MinusEqualsToken &&
        left.Kind == node.Kind && left.Span == node.Span && ReferenceEquals(left.SyntaxTree, node.SyntaxTree);
}
