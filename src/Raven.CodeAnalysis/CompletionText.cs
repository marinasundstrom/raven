using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class CompletionText
{
    internal static string SafeToDisplayString(Symbol symbol)
    {
        try
        {
            return symbol.ToDisplayString(SymbolDisplayFormat.RavenSignatureFormat);
        }
        catch
        {
            return symbol.Name;
        }
    }

    internal static (string displayText, string insertionText, string dedupKey) CreateParts(Symbol symbol, bool enableCharKeyword, bool hasExistingArgumentList)
    {
        var escapedName = EscapeIdentifierForInsertion(symbol.Name, enableCharKeyword);
        var insertionText = symbol is MethodSymbol && !hasExistingArgumentList
            ? escapedName + "()"
            : escapedName;
        var displayText = GetCompletionDisplayText(symbol, escapedName);
        var dedupKey = GetCompletionDedupKey(symbol, displayText);

        return (displayText, insertionText, dedupKey);
    }

    private static string GetCompletionDisplayText(Symbol symbol, string escapedName)
        => symbol switch
        {
            UnionCaseTypeSymbol unionCase => ((NamedTypeSymbol)unionCase).FormatUnionCaseForDiagnostic(),
            NamedTypeSymbol { Arity: > 0 } type =>
                $"{escapedName}<{string.Join(", ", type.TypeParameters.TakeLast(type.Arity).Select(parameter => parameter.Name))}>",
            MethodSymbol { Arity: > 0 } method =>
                $"{escapedName}<{string.Join(", ", method.TypeParameters.Select(parameter => parameter.Name))}>",
            _ => escapedName
        };

    private static string GetCompletionDedupKey(Symbol symbol, string displayText)
        => symbol switch
        {
            UnionCaseTypeSymbol => displayText,
            NamedTypeSymbol { Arity: > 0 } type => $"{type.Name}`{type.Arity}",
            MethodSymbol { Arity: > 0 } method => $"{method.Name}`{method.Arity}",
            _ => symbol.Name
        };

    internal static string EscapeIdentifierForInsertion(string identifier, bool enableCharKeyword)
    {
        if (string.IsNullOrEmpty(identifier))
            return identifier;

        if (SyntaxFacts.RequiresBacktickEscaping(identifier))
            return "`" + identifier + "`";

        return SyntaxFacts.TryParseKeyword(identifier, out var keyword) &&
            (keyword != SyntaxKind.CharKeyword || enableCharKeyword)
            ? "@" + identifier
            : identifier;
    }

    internal static string GetPrefix(SyntaxToken identifier, int position)
    {
        if (position < identifier.SpanStart || position >= identifier.Span.End)
            return identifier.ValueText;

        var prefix = identifier.Text[..(position - identifier.SpanStart)];
        return prefix.StartsWith('@') || prefix.StartsWith('`') ? prefix[1..] : prefix;
    }

    internal static bool NameMatchesPrefix(string symbolName, string prefix)
    {
        if (string.IsNullOrEmpty(prefix))
            return true;

        if (symbolName.StartsWith(prefix, StringComparison.OrdinalIgnoreCase))
            return true;

        return symbolName.Length > 1 &&
            symbolName[0] == '@' &&
            symbolName.AsSpan(1).StartsWith(prefix.AsSpan(), StringComparison.OrdinalIgnoreCase);
    }
}
