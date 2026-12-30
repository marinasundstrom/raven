using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct CompletionSite(SyntaxToken Token, int Position, bool ForceInsertionAtCaret, bool IsNonCode)
{
    internal static readonly ImmutableArray<string> BasicKeywords =
    [
        "if", "else", "while", "for", "return", "let", "var", "const", "new", "true", "false", "null"
    ];

    internal static CompletionSite Create(SyntaxTree tree, int position)
    {
        // Trivia belongs to the caret token. Semantic lookup needs the last non-whitespace token.
        var text = tree.GetText();
        var root = tree.GetRoot();
        var left = position > 0 ? position - 1 : 0;
        var caret = root.FindToken(left);
        var search = left;
        var insert = position == 0;
        while (search >= 0 && search < text.Length && char.IsWhiteSpace(text[search]))
        {
            if (search == 0 || text[search] is '\r' or '\n')
                insert = true;
            search--;
        }

        var token = search < 0 || search == left ? caret : root.FindToken(search);
        return new(token, position, insert, IsNonCodePosition(caret, position));
    }

    internal ImmutableArray<CompletionItem> GetFallback()
    {
        if (IsNonCode)
            return [];

        var prefix = string.Empty;
        var replacement = new TextSpan(Position, 0);
        if (!ForceInsertionAtCaret && Token.Kind == SyntaxKind.IdentifierToken &&
            Position >= Token.SpanStart && Position <= Token.Span.End)
        {
            prefix = CompletionText.GetPrefix(Token, Position);
            replacement = Token.Span;
        }

        var items = ImmutableArray.CreateBuilder<CompletionItem>();
        foreach (var keyword in BasicKeywords)
        {
            if (keyword.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
                items.Add(new CompletionItem(keyword, keyword, replacement));
        }
        return items.ToImmutable();
    }

    internal static bool IsNonCodePosition(SyntaxToken token, int position)
    {
        if (position <= 0)
            return false;

        if (InsideComment(token.LeadingTrivia, position) || InsideComment(token.TrailingTrivia, position))
            return true;

        if (position <= token.Span.Start || position > token.Span.End)
            return false;

        if (token.Parent is InterpolatedStringTextSyntax || token.Kind == SyntaxKind.StringStartToken)
            return true;

        if (token.Kind == SyntaxKind.MultiLineStringLiteralToken)
            return position < token.Span.End || token.Text.Length < 6 ||
                !token.Text.EndsWith("\"\"\"", StringComparison.Ordinal);

        if (token.Kind is SyntaxKind.StringLiteralToken or SyntaxKind.CharacterLiteralToken)
        {
            var delimiter = token.Kind == SyntaxKind.CharacterLiteralToken ? '\'' : '"';
            return position < token.Span.End || token.Text.Length < 2 || token.Text[^1] != delimiter;
        }

        return false;
    }

    private static bool InsideComment(SyntaxTriviaList triviaList, int position)
    {
        foreach (var trivia in triviaList)
        {
            if (position <= trivia.Span.Start || position > trivia.Span.End)
                continue;

            if (trivia.Kind is SyntaxKind.SingleLineCommentTrivia or SyntaxKind.DocumentationCommentTrivia)
                return true;

            if (trivia.Kind == SyntaxKind.MultiLineCommentTrivia &&
                (position < trivia.Span.End || !trivia.Text.EndsWith("*/", StringComparison.Ordinal)))
                return true;
        }

        return false;
    }
}
