using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnusedPropertyCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(UnusedPropertyCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds = [UnusedPropertyAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, UnusedPropertyAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var root = context.Document.SyntaxTree?.GetRoot(context.CancellationToken);
        var node = root?.FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);
        var declaration = node?.FirstAncestorOrSelf<PropertyDeclarationSyntax>();
        if (declaration is null || declaration.Identifier.Span != diagnostic.Location.SourceSpan)
            return;

        var span = GetRemovalSpan(declaration, context.Document.Text);
        context.RegisterCodeFix(CodeAction.CreateTextChange(
            "Remove unused property", context.Document.Id, new TextChange(span, string.Empty), EquivalenceKey));
    }

    private static TextSpan GetRemovalSpan(PropertyDeclarationSyntax declaration, SourceText text)
    {
        var span = declaration.Span;
        if (declaration.Parent is TypeDeclarationSyntax { Members.Count: 1 } owner)
        {
            var bodyStart = owner.OpenBraceToken.Span.End;
            var bodyEnd = owner.CloseBraceToken.SpanStart;
            if (IsWhitespace(text, bodyStart, span.Start) && IsWhitespace(text, span.End, bodyEnd))
                return TextSpan.FromBounds(bodyStart, bodyEnd);
        }

        // Remove a whole line only when no other text shares it.
        var start = span.Start;
        var end = span.End;
        while (start > 0 && text[start - 1] is ' ' or '\t')
            start--;
        while (end < text.Length && text[end] is ' ' or '\t')
            end++;
        if ((start > 0 && text[start - 1] is not ('\r' or '\n')) ||
            (end < text.Length && text[end] is not ('\r' or '\n')))
            return TextSpan.FromBounds(span.Start, end);

        if (end < text.Length && text[end] == '\r')
            end++;
        if (end < text.Length && text[end] == '\n')
            end++;
        return TextSpan.FromBounds(start, end);
    }

    private static bool IsWhitespace(SourceText text, int start, int end)
    {
        for (var i = start; i < end; i++)
        {
            if (!char.IsWhiteSpace(text[i]))
                return false;
        }
        return true;
    }
}
