using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text;

namespace Raven.CodeAnalysis.Syntax;

internal readonly record struct InterpolationPart(InterpolatedStringContentSyntax Content, string? Text);

internal static class InterpolationParts
{
    internal static IEnumerable<InterpolationPart> Read(InterpolatedStringExpressionSyntax syntax, bool includeEmptyText = false)
    {
        var chunks = syntax.StringStartToken.Text == "\"\"\"" ? MultilineChunks(syntax) : null;
        var index = 0;
        foreach (var part in syntax.Contents)
        {
            if (part is InterpolatedStringTextSyntax literal)
            {
                var text = chunks is null ? literal.Token.ValueText : chunks[index];
                if (chunks is null || includeEmptyText || text.Length != 0)
                    yield return new(part, text);
            }
            else
            {
                yield return new(part, null);
                index++;
            }
        }
    }

    private static string[] MultilineChunks(InterpolatedStringExpressionSyntax syntax)
    {
        // Holes participate in indentation like non-whitespace content.
        // Retry with a fresh marker only if the literal contains it.
        var raw = new StringBuilder();
        var marker = "\u0001\u0002";
        var discriminator = 0;
        while (true)
        {
            var collision = false;
            foreach (var part in syntax.Contents)
            {
                if (part is InterpolatedStringTextSyntax literal)
                {
                    var text = literal.Token.ValueText;
                    if (text.Contains(marker, StringComparison.Ordinal))
                    {
                        collision = true;
                        break;
                    }
                    raw.Append(text);
                }
                else
                    raw.Append(marker);
            }
            if (!collision)
                return TrimMultilineTemplate(raw.ToString()).Split(marker, StringSplitOptions.None);

            raw.Clear();
            marker = "\u0001" + (++discriminator).ToString(CultureInfo.InvariantCulture) + "\u0002";
        }
    }

    private static string TrimMultilineTemplate(string template)
    {
        if (string.IsNullOrEmpty(template))
            return string.Empty;

        // Normalize CRLF to LF for trimming logic.
        template = template.Replace("\r\n", "\n");

        // Remove the first newline if present (common triple-quoted form).
        if (template.StartsWith("\n", StringComparison.Ordinal))
            template = template.Substring(1);

        // Determine indentation from the final line (the whitespace before the closing delimiter).
        var lastNl = template.LastIndexOf('\n');
        if (lastNl < 0)
            return template;

        var suffix = template.Substring(lastNl + 1);
        if (!suffix.All(static ch => ch == ' ' || ch == '\t'))
            return template;

        var indent = suffix;

        // Drop the final newline + indent line entirely.
        template = template.Substring(0, lastNl);

        if (indent.Length == 0)
            return template;

        // Remove the indentation prefix from each line when present.
        var lines = template.Split('\n');
        for (var i = 0; i < lines.Length; i++)
        {
            var line = lines[i];
            if (line.StartsWith(indent, StringComparison.Ordinal))
                lines[i] = line.Substring(indent.Length);
        }

        return string.Join("\n", lines);
    }
}
