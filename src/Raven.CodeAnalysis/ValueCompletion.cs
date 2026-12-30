using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct ValueCompletion(string Prefix, TextSpan ReplacementSpan, bool EnableCharKeyword, bool HasArgumentList)
{
    internal static bool IsValueStart(SyntaxToken token)
        => token.Parent switch
        {
            ArgumentListSyntax list => list.OpenParenToken == token && list.Parent is InvocationExpressionSyntax,
            BracketedArgumentListSyntax list => list.OpenBracketToken == token &&
                list.Parent is ElementAccessExpressionSyntax or ElementBindingExpressionSyntax,
            EqualsValueClauseSyntax clause => clause.EqualsToken == token,
            AssignmentStatementSyntax statement => statement.OperatorToken == token,
            AssignmentExpressionSyntax expression => expression.OperatorToken == token,
            _ => false
        };

    internal static TypeSyntax? GetAnnotation(SyntaxNode? declaration)
        => declaration switch
        {
            VariableDeclaratorSyntax variable => variable.TypeAnnotation?.Type,
            ParameterSyntax parameter => parameter.TypeAnnotation?.Type,
            PropertyDeclarationSyntax property => property.Type.Type,
            EventDeclarationSyntax eventDeclaration => eventDeclaration.Type.Type,
            IndexerDeclarationSyntax indexer => indexer.Type.Type,
            _ => null
        };

    // Only descend into alternatives of the target itself. Array lengths and
    // nested element types do not describe values of the enclosing type.
    internal static bool HasNullAlternative(TypeSyntax type)
        => type switch
        {
            NullTypeSyntax => true,
            ParenthesizedTypeSyntax group => HasNullAlternative(group.Type),
            UnionTypeSyntax union => union.Types.Any(HasNullAlternative),
            _ => false
        };

    internal static ExpressionSyntax? GetAssignmentLeft(SyntaxToken token, int position)
    {
        if (token.GetAncestor<AssignmentExpressionSyntax>() is { } expression)
            return position >= expression.OperatorToken.Span.End ? expression.Left as ExpressionSyntax : null;

        if (token.GetAncestor<AssignmentStatementSyntax>() is { } statement)
            return position >= statement.OperatorToken.Span.End ? statement.Left as ExpressionSyntax : null;

        return null;
    }

    internal static CompletionItem? GetLiteralItem(TypeSymbol? type, int position)
    {
        if (type is null)
            return null;

        var literal = CompletionMembers.UnwrapAliases(type);
        if (literal is not (LiteralTypeSymbol or NullTypeSymbol))
            return null;

        return new CompletionItem(literal.Name, literal.Name, new TextSpan(position, 0),
            Description: CompletionText.SafeToDisplayString(literal), Symbol: literal);
    }

    internal bool AllowsTypes
    {
        get
        {
            var index = 0;
            while (index < Prefix.Length && Prefix[index] == '@')
                index++;
            return index < Prefix.Length && char.IsUpper(Prefix[index]);
        }
    }

    internal static bool IsValueSymbol(Symbol symbol, bool allowTypes)
        => symbol is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol or EventSymbol
            or MethodSymbol { IsConstructor: false } or NamespaceSymbol || allowTypes && symbol is TypeSymbol;

    internal void AddSymbol(Symbol symbol, HashSet<string> seen, List<CompletionItem> items)
    {
        if (CompletionText.NameMatchesPrefix(symbol.Name, Prefix))
            AddMatchedSymbol(symbol, seen, items);
    }

    internal void AddMatchedSymbol(Symbol symbol, HashSet<string> seen, List<CompletionItem> items)
    {
        var (display, insertion, key) = CompletionText.CreateParts(symbol, EnableCharKeyword, HasArgumentList);
        if (seen.Add(key))
            items.Add(new CompletionItem(display, insertion, ReplacementSpan, CompletionMembers.GetDefaultCursorOffset(symbol, insertion),
                CompletionText.SafeToDisplayString(symbol), symbol));
    }

    internal void AddKeywords(HashSet<string> seen, List<CompletionItem> items)
    {
        foreach (var keyword in CompletionSite.BasicKeywords)
        {
            if (keyword.StartsWith(Prefix, StringComparison.OrdinalIgnoreCase) && seen.Add(keyword))
                items.Add(new CompletionItem(keyword, keyword, ReplacementSpan));
        }
    }
}
