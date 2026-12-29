using System.Collections.Immutable;

using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PragmaWarningSuppressionCodeFixProvider : CodeFixProvider
{
    private const string Directive = "pragma warning disable-next-line";
    private static readonly char[] Separators = [',', ' ', '\t'];
    private static readonly ImmutableArray<string> FixableIds = ["*"];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!diagnostic.Location.IsInSource || diagnostic.Severity == DiagnosticSeverity.Error ||
            diagnostic.Id == CompilerDiagnostics.UnreachableCodeDetected.Id || string.IsNullOrWhiteSpace(diagnostic.Id))
            return;

        if (CreateChange(context.Document.Text, diagnostic.Location.SourceSpan.Start, diagnostic.Id) is not { } change)
            return;

        context.RegisterCodeFix(CodeAction.CreateTextChange(
            $"Suppress {diagnostic.Id} with pragma", context.Document.Id, change,
            $"{nameof(PragmaWarningSuppressionCodeFixProvider)}:{diagnostic.Id}"));
    }

    private static TextChange? CreateChange(SourceText text, int position, string id)
    {
        if (position < 0 || position > text.Length)
            return null;

        var start = position - text.GetLineAndColumn(position).column + 1;
        var newline = "\n";
        if (start > 0)
        {
            var end = start - 1;
            if (text[end] == '\n' && end > 0 && text[end - 1] == '\r')
                end--;

            var previousStart = end - text.GetLineAndColumn(end).column + 1;
            var cursor = previousStart;
            while (cursor < end && text[cursor] is ' ' or '\t')
                cursor++;

            if (cursor < end && text[cursor] is '#' or '/')
            {
                var line = text.ToString(TextSpan.FromBounds(cursor, end));
                var offset = GetIdsOffset(line);
                if (offset >= 0)
                {
                    // Stacking directives would retarget the original one.
                    var ids = line[offset..].Split(Separators, StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries);
                    var hasId = false;
                    foreach (var item in ids)
                    {
                        var token = item.TrimEnd(';');
                        if (token == "*" || string.Equals(token, id, StringComparison.OrdinalIgnoreCase))
                            return null;
                        if (token.Length > 0)
                            hasId = true;
                    }

                    if (!hasId)
                        return null;
                    return new TextChange(new TextSpan(cursor + offset, 0), " " + id);
                }
            }

            newline = text.ToString(TextSpan.FromBounds(end, start));
        }
        else
        {
            var end = position;
            while (end < text.Length && text[end] is not ('\r' or '\n'))
                end++;
            if (end < text.Length && text[end] == '\r')
                newline = end + 1 < text.Length && text[end + 1] == '\n' ? "\r\n" : "\r";
        }

        var indentEnd = start;
        while (indentEnd < text.Length && text[indentEnd] is ' ' or '\t')
            indentEnd++;
        var indent = text.ToString(TextSpan.FromBounds(start, indentEnd));
        return new TextChange(new TextSpan(start, 0), $"{indent}#{Directive} {id}{newline}");
    }

    private static int GetIdsOffset(string line)
    {
        if (!line.StartsWith('#') && !line.StartsWith("//", StringComparison.Ordinal))
            return -1;

        var body = line[(line[0] == '#' ? 1 : 2)..].TrimStart();
        if (body.StartsWith("raven ", StringComparison.OrdinalIgnoreCase))
            body = body["raven ".Length..].TrimStart();

        return body.StartsWith(Directive, StringComparison.OrdinalIgnoreCase)
            ? line.Length - body.Length + Directive.Length
            : -1;
    }
}
