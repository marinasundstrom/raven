using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Documentation;

internal static partial class ExternalDocumentationEmitter
{
    public static IEnumerable<DocumentationEmissionEntry> Collect(
        NamespaceSymbol sourceNamespace, IEnumerable<Symbol> additionalSymbols, bool includeMarkdown = true)
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var symbol in EnumerateDocumentableSymbols(sourceNamespace))
        {
            if (TryCreateEntry(symbol, includeMarkdown, seen, out var entry))
                yield return entry;
        }

        foreach (var symbol in additionalSymbols)
        {
            if (TryCreateEntry(symbol, includeMarkdown, seen, out var entry))
                yield return entry;
        }
    }

    private static bool TryCreateEntry(
        Symbol symbol,
        bool includeMarkdown,
        HashSet<string> seen,
        [NotNullWhen(true)] out DocumentationEmissionEntry? entry)
    {
        entry = null;

        if (symbol.IsImplicitlyDeclared)
            return false;

        if (symbol.GetDocumentationComment() is not DocumentationComment comment || string.IsNullOrWhiteSpace(comment.Content))
            return false;

        if (!includeMarkdown &&
            comment.Format == DocumentationFormat.Markdown &&
            !LooksLikeXmlDocumentation(comment.Content))
        {
            return false;
        }

        if (!DocumentationCommentIdBuilder.TryGetMemberId(symbol, out var memberId))
            return false;

        if (!seen.Add(memberId))
            return false;

        entry = new DocumentationEmissionEntry(memberId, comment);
        return true;
    }

    private static IEnumerable<Symbol> EnumerateDocumentableSymbols(NamespaceSymbol namespaceSymbol)
    {
        foreach (var member in namespaceSymbol.GetMembers())
        {
            switch (member)
            {
                case NamespaceSymbol nestedNamespace:
                    yield return nestedNamespace;
                    foreach (var nested in EnumerateDocumentableSymbols(nestedNamespace))
                        yield return nested;
                    break;
                case NamedTypeSymbol namedType:
                    foreach (var nested in EnumerateDocumentableSymbols(namedType))
                        yield return nested;
                    break;
            }
        }
    }

    private static IEnumerable<Symbol> EnumerateDocumentableSymbols(NamedTypeSymbol typeSymbol)
    {
        yield return typeSymbol;

        foreach (var member in typeSymbol.GetMembers())
        {
            if (member is NamedTypeSymbol nestedType)
            {
                foreach (var nested in EnumerateDocumentableSymbols(nestedType))
                    yield return nested;
                continue;
            }

            if (member is MethodSymbol { AssociatedSymbol: not null })
                continue;

            if (member is not MethodSymbol and not PropertySymbol and not FieldSymbol and not EventSymbol)
                continue;

            yield return member;
        }
    }

    private static bool LooksLikeXmlDocumentation(string content)
    {
        if (string.IsNullOrWhiteSpace(content))
            return false;

        return content.TrimStart().StartsWith("<", StringComparison.Ordinal);
    }

}
