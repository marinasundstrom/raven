using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal static class BlockDeclarationSyntax
{
    internal static bool IsDeclarationBindingKeyword(SyntaxKind kind)
        => kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword;

    internal static bool IsExistingTarget(SingleVariableDesignationSyntax designation)
    {
        if (IsDeclarationBindingKeyword(designation.BindingKeyword.Kind))
            return false;

        for (var node = designation.Parent; node is not null; node = node.Parent)
        {
            switch (node)
            {
                case VariablePatternSyntax pattern when IsDeclarationBindingKeyword(pattern.BindingKeyword.Kind)
                    && Contains(pattern.Designation, designation):
                case PatternDeclarationAssignmentStatementSyntax declaration when Contains(declaration.Left, designation):
                    return false;
                case AssignmentStatementSyntax statement when Contains(statement.Left, designation):
                case AssignmentExpressionSyntax expression when Contains(expression.Left, designation):
                    return true;
            }
        }

        return false;
    }

    private static bool Contains(SyntaxNode root, SyntaxNode node)
        => ReferenceEquals(root.SyntaxTree, node.SyntaxTree) && root.Span.Contains(node.Span);

    internal static SyntaxNode? GetBindingOwner(SingleVariableDesignationSyntax designation)
    {
        // Owner precedence matters when patterns are nested inside other constructs.
        if (designation.FirstAncestorOrSelf<MatchExpressionSyntax>() is { } match)
            return match;
        if (designation.FirstAncestorOrSelf<PostfixMatchExpressionSyntax>() is { } postfix)
            return postfix;
        if (designation.FirstAncestorOrSelf<MatchStatementSyntax>() is { } statement)
            return statement;
        if (designation.FirstAncestorOrSelf<IfStatementSyntax>() is { } conditional && Contains(conditional.Condition, designation))
            return conditional;
        if (designation.FirstAncestorOrSelf<IsPatternExpressionSyntax>() is { } test)
            return test;
        if (designation.FirstAncestorOrSelf<IfPatternStatementSyntax>() is { } ifStatement)
            return ifStatement;
        if (designation.FirstAncestorOrSelf<IfPatternExpressionSyntax>() is { } ifExpression)
            return ifExpression;
        if (designation.FirstAncestorOrSelf<WhilePatternStatementSyntax>() is { } loop)
            return loop;
        if (designation.FirstAncestorOrSelf<ForStatementSyntax>() is { } iteration)
            return iteration;
        if (designation.FirstAncestorOrSelf<CollectionComprehensionElementSyntax>() is { } collection)
            return collection.FirstAncestorOrSelf<CollectionExpressionSyntax>() ?? (SyntaxNode)collection;
        if (designation.FirstAncestorOrSelf<DictionaryComprehensionElementSyntax>() is { } dictionary)
            return dictionary.FirstAncestorOrSelf<CollectionExpressionSyntax>() ?? (SyntaxNode)dictionary;
        if (designation.FirstAncestorOrSelf<PatternDeclarationAssignmentStatementSyntax>() is { } declaration)
            return declaration;
        if (designation.FirstAncestorOrSelf<AssignmentStatementSyntax>() is { } assignment && Contains(assignment.Left, designation))
            return assignment;
        if (designation.FirstAncestorOrSelf<AssignmentExpressionSyntax>() is { } expression && Contains(expression.Left, designation))
            return expression;

        return null;
    }

    internal static SyntaxNode GetLexicalScope(SyntaxNode declaration)
    {
        if (declaration is SingleVariableDesignationSyntax designation && GetBindingOwner(designation) is { } owner)
            return owner is PatternDeclarationAssignmentStatementSyntax ? owner.Parent ?? owner : owner;

        for (var node = declaration; node is not null; node = node.Parent)
        {
            if (node is UseDeclarationStatementSyntax { InBlockClause: { } clause })
                return clause.Block;
            if (node is BlockSyntax or BlockStatementSyntax or CompilationUnitSyntax)
                return node;
        }

        return declaration.Parent ?? declaration;
    }
}
