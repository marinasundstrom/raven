using System;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class BodyStyleAnalysis
{
    internal static void Register(AnalysisContext context, Action<SyntaxNodeAnalysisContext> action) =>
        context.RegisterSyntaxNodeAction(action,
            SyntaxKind.MethodDeclaration,
            SyntaxKind.FunctionStatement,
            SyntaxKind.AccessorDeclaration,
            SyntaxKind.GetAccessorDeclaration,
            SyntaxKind.SetAccessorDeclaration,
            SyntaxKind.InitAccessorDeclaration,
            SyntaxKind.AddAccessorDeclaration,
            SyntaxKind.RemoveAccessorDeclaration,
            SyntaxKind.ConstructorDeclaration,
            SyntaxKind.OperatorDeclaration,
            SyntaxKind.ConversionOperatorDeclaration);

    internal static Location? GetLocation(SyntaxNode node, bool preferBlock) =>
        node switch
        {
            MethodDeclarationSyntax m => GetLocation(m.Body, m.ExpressionBody, preferBlock, m.Identifier),
            FunctionStatementSyntax f => GetLocation(f.Body, f.ExpressionBody, preferBlock, f.Identifier),
            AccessorDeclarationSyntax a => GetLocation(a.Body, a.ExpressionBody, preferBlock, a.Keyword),
            ConstructorDeclarationSyntax c => GetLocation(c.Body, c.ExpressionBody, preferBlock),
            OperatorDeclarationSyntax op => GetLocation(op.Body, op.ExpressionBody, preferBlock),
            ConversionOperatorDeclarationSyntax conversion => GetLocation(conversion.Body, conversion.ExpressionBody, preferBlock),
            _ => null
        };

    private static Location? GetLocation(BlockStatementSyntax? block, ArrowExpressionClauseSyntax? arrow,
        bool preferBlock, SyntaxToken? name = null)
    {
        if (preferBlock)
            return block is null && arrow is not null ? name?.GetLocation() ?? arrow.GetLocation() : null;

        if (arrow is not null || block is null || GetConvertibleExpression(block) is null)
            return null;

        return name?.GetLocation() ?? block.GetLocation();
    }

    internal static ExpressionSyntax? GetConvertibleExpression(BlockStatementSyntax body)
    {
        var statements = body.Statements;
        if (statements.Count != 1)
            return null;

        return statements[0] switch
        {
            ReturnStatementSyntax result => result.Expression,
            ExpressionStatementSyntax statement => statement.Expression,
            _ => null
        };
    }
}
