using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal static class ImportCompletion
{
    internal static bool TryGet(
        Compilation compilation,
        SyntaxTree syntaxTree,
        int position,
        out ImmutableArray<CompletionItem> completions)
    {
        completions = default;

        var sourceText = syntaxTree.GetText();
        var content = sourceText.ToString();
        if (!IsImportLineCompletionContext(content, position))
            return false;

        var searchPosition = Math.Max(0, position - 1);
        while (searchPosition > 0 &&
               searchPosition < content.Length &&
               char.IsWhiteSpace(content[searchPosition]))
        {
            searchPosition--;
        }

        var token = syntaxTree.GetRoot().FindToken(searchPosition);
        if (!TryGetImportCompletionTarget(token, position, out var receiverName, out var prefix, out var replacementSpan) ||
            receiverName is null)
            return false;

        var receiver = TryResolveImportNamespaceOrType(compilation, receiverName);
        if (receiver is null)
        {
            completions = ImmutableArray<CompletionItem>.Empty;
            return true;
        }

        completions = BuildImportDirectiveMemberCompletions(compilation, receiver, prefix, replacementSpan, syntaxTree.Options.EnableCharKeyword);
        return true;
    }

    private static bool IsImportLineCompletionContext(string content, int position)
    {
        if ((uint)position > (uint)content.Length)
            return false;

        var lineStart = position;
        while (lineStart > 0 && content[lineStart - 1] is not '\r' and not '\n')
            lineStart--;

        var line = content.AsSpan(lineStart, position - lineStart).TrimStart();
        return line.Length > 6 && line.StartsWith("import", StringComparison.Ordinal) && char.IsWhiteSpace(line[6]);
    }

    private static bool TryGetImportCompletionTarget(
        SyntaxToken token,
        int position,
        [NotNullWhen(true)] out NameSyntax? receiverName,
        out string prefix,
        out TextSpan replacementSpan)
    {
        if (token.GetAncestor<QualifiedNameSyntax>() is { Right: SimpleNameSyntax simple } qualified &&
            IsAtImportCompletionName(qualified, simple.Identifier, position))
        {
            receiverName = qualified.Left;
            prefix = CompletionText.GetPrefix(simple.Identifier, position);
            replacementSpan = GetImportCompletionReplacementSpan(simple.Identifier, position);
            return true;
        }

        if (token.GetAncestor<MemberAccessExpressionSyntax>() is { Expression: NameSyntax memberReceiver } memberAccess &&
            position >= memberAccess.OperatorToken.Span.End)
        {
            var identifier = memberAccess.Name.Identifier;
            receiverName = memberReceiver;
            prefix = CompletionText.GetPrefix(identifier, position);
            replacementSpan = GetImportCompletionReplacementSpan(identifier, position);
            return true;
        }

        receiverName = null;
        prefix = string.Empty;
        replacementSpan = default;
        return false;
    }

    private static TextSpan GetImportCompletionReplacementSpan(SyntaxToken token, int position)
        => token.IsMissing
            ? new TextSpan(position, 0)
            : token.Span;

    private static bool IsAtImportCompletionName(QualifiedNameSyntax qualified, SyntaxToken token, int position)
        => position >= token.Position ||
           (token.IsMissing && position >= qualified.DotToken.Span.End);

    private static NamespaceOrTypeSymbol? TryResolveImportNamespaceOrType(Compilation compilation, NameSyntax name)
    {
        return name switch
        {
            IdentifierNameSyntax identifier => LookupRootMember(compilation, identifier.Identifier.ValueText, 0),
            QualifiedNameSyntax qualified => TryResolveImportQualifiedNamespaceOrType(compilation, qualified),
            GenericNameSyntax generic => LookupRootMember(compilation, generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
            _ => null
        };
    }

    private static NamespaceOrTypeSymbol? TryResolveImportQualifiedNamespaceOrType(Compilation compilation, QualifiedNameSyntax qualified)
    {
        var left = TryResolveImportNamespaceOrType(compilation, qualified.Left);
        if (left is null)
            return null;

        return qualified.Right switch
        {
            IdentifierNameSyntax identifier => LookupQualifiedMember(compilation, left, identifier.Identifier.ValueText, arity: 0),
            GenericNameSyntax generic => LookupQualifiedMember(compilation, left, generic.Identifier.ValueText, generic.TypeArgumentList.Arguments.Count),
            _ => null
        };
    }

    private static NamespaceOrTypeSymbol? LookupRootMember(
        Compilation compilation,
        string name,
        int arity)
    {
        if (string.IsNullOrWhiteSpace(name))
            return null;

        compilation.EnsureSetup();

        return LookupQualifiedMember(compilation, compilation.GlobalNamespace, name, arity);
    }

    private static NamespaceOrTypeSymbol? LookupQualifiedMember(
        Compilation compilation,
        NamespaceOrTypeSymbol? container,
        string name,
        int arity)
    {
        if (container is null || string.IsNullOrWhiteSpace(name))
            return null;

        if (container is NamespaceSymbol namespaceSymbol)
        {
            var directMember = (NamespaceOrTypeSymbol?)namespaceSymbol.LookupNamespace(name)
                ?? SelectTypeMember(namespaceSymbol.GetMembers(name).OfType<NamedTypeSymbol>(), arity)
                ?? (NamespaceOrTypeSymbol?)namespaceSymbol.LookupType(name);
            if (directMember is not null)
                return directMember;

            foreach (var member in GetNamespaceCompletionMembers(compilation, namespaceSymbol).OfType<NamespaceOrTypeSymbol>())
            {
                if (!string.Equals(member.Name, name, StringComparison.Ordinal))
                    continue;

                if (member is NamedTypeSymbol namedType && namedType.Arity != arity)
                    continue;

                return member;
            }

            return null;
        }

        if (container is TypeSymbol typeSymbol)
            return SelectTypeMember(typeSymbol.GetMembers(name).OfType<NamedTypeSymbol>(), arity);

        return null;
    }

    private static NamedTypeSymbol? SelectTypeMember(IEnumerable<NamedTypeSymbol> candidates, int arity)
    {
        foreach (var candidate in candidates)
        {
            if (candidate.Arity == arity)
                return candidate;
        }

        return null;
    }

    private static ImmutableArray<CompletionItem> BuildImportDirectiveMemberCompletions(
        Compilation compilation,
        NamespaceOrTypeSymbol nsOrType,
        string prefix,
        TextSpan replacementSpan,
        bool enableCharKeyword)
    {
        var completions = ImmutableArray.CreateBuilder<CompletionItem>();
        var seen = new HashSet<string>(StringComparer.Ordinal);

        if (CompletionText.NameMatchesPrefix("*", prefix))
        {
            completions.Add(new CompletionItem(
                DisplayText: "*",
                InsertionText: "*",
                ReplacementSpan: replacementSpan,
                Description: "Import all accessible members"));
        }

        var members = nsOrType is NamespaceSymbol importNamespace
            ? GetNamespaceCompletionMembers(compilation, importNamespace)
            : nsOrType.GetMembers()
                .Where(IsAccessibleForImportCompletion)
                .Where(IsImportDirectiveTypeMemberCompletion);

        foreach (var member in members)
        {
            if (!CompletionText.NameMatchesPrefix(member.Name, prefix))
                continue;

            var (displayText, insertText, dedupKey) = CompletionText.CreateParts(member, enableCharKeyword, hasExistingArgumentList: false);
            if (!seen.Add(dedupKey))
                continue;

            completions.Add(new CompletionItem(
                DisplayText: displayText,
                InsertionText: insertText,
                ReplacementSpan: replacementSpan,
                CursorOffset: member is TypeSymbol ? insertText.Length : null,
                Description: CompletionText.SafeToDisplayString(member),
                Symbol: member));
        }

        return completions.ToImmutable();
    }

    private static IEnumerable<Symbol> GetNamespaceCompletionMembers(Compilation compilation, NamespaceSymbol namespaceSymbol)
    {
        var includeNamespaceMembers = compilation.Options.AllowNamespaceMembers &&
                                      compilation.Options.AllowNamespaceMemberImports;

        return namespaceSymbol.GetMembers()
            .Concat(compilation.GetNamespaceMembers(namespaceSymbol, includeNamespaceMembers))
            .Where(IsAccessibleForImportCompletion);
    }

    private static bool IsAccessibleForImportCompletion(Symbol symbol)
        => symbol.DeclaredAccessibility is Accessibility.NotApplicable
            or Accessibility.Public
            or Accessibility.Internal
            or Accessibility.ProtectedOrInternal;

    private static bool IsImportDirectiveTypeMemberCompletion(Symbol member)
        => member is NamespaceOrTypeSymbol or FieldSymbol { IsConst: true };
}
