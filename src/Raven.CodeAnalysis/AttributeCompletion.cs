using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct AttributeCompletion(NameSyntax? Receiver, string Prefix, TextSpan ReplacementSpan)
{
    internal static AttributeCompletion? Create(AttributeSyntax attribute, int position, string fallbackPrefix, TextSpan fallbackSpan)
    {
        var name = attribute.Name;
        if (position < name.Span.Start || position > name.Span.End ||
            attribute.ArgumentList is { } arguments && position >= arguments.Span.Start)
            return null;

        if (name is QualifiedNameSyntax qualified && qualified.Right is SimpleNameSyntax right &&
            position >= qualified.DotToken.Span.End)
            return FromIdentifier(qualified.Left, right.Identifier, position);

        return name is SimpleNameSyntax simple
            ? FromIdentifier(null, simple.Identifier, position)
            : new AttributeCompletion(null, fallbackPrefix, fallbackSpan);
    }

    private static AttributeCompletion FromIdentifier(NameSyntax? receiver, SyntaxToken identifier, int position)
        => identifier.IsMissing
            ? new AttributeCompletion(receiver, string.Empty, new TextSpan(position, 0))
            : new AttributeCompletion(receiver, CompletionText.GetPrefix(identifier, position), identifier.Span);

    internal static bool IsAttributeType(NamedTypeSymbol type)
        => type.Name.EndsWith("Attribute", StringComparison.Ordinal) ||
           type.BaseType?.ToFullyQualifiedMetadataName() == "System.Attribute";

    internal void AddItems(IEnumerable<Symbol> accessibleSymbols, bool enableCharKeyword, HashSet<string> seen, List<CompletionItem> items)
    {
        const string suffix = "Attribute";
        foreach (var symbol in accessibleSymbols)
        {
            if (!CompletionText.NameMatchesPrefix(symbol.Name, Prefix))
                continue;

            if (symbol is NamespaceSymbol ns && Receiver is not null)
            {
                var (display, insertion, key) = CompletionText.CreateParts(ns, enableCharKeyword, false);
                if (seen.Add(key))
                    items.Add(new CompletionItem(display, insertion, ReplacementSpan, Description: CompletionText.SafeToDisplayString(ns), Symbol: ns));
                continue;
            }

            if (symbol is not NamedTypeSymbol type || !IsAttributeType(type) ||
                !seen.Add(type.ToFullyQualifiedMetadataName() ?? type.Name))
                continue;

            var name = type.Name;
            if (name.Length > suffix.Length && name.EndsWith(suffix, StringComparison.Ordinal))
                name = name[..^suffix.Length];

            var escaped = CompletionText.EscapeIdentifierForInsertion(name, enableCharKeyword);
            items.Add(new CompletionItem(escaped, escaped, ReplacementSpan, escaped.Length, CompletionText.SafeToDisplayString(type), type));
        }
    }
}
