using System;
using System.Collections.Generic;
using System.Linq;

namespace Raven.CodeAnalysis.Syntax;

internal readonly record struct InterpolationPart(InterpolatedStringContentSyntax Content, string? Text);

internal static class InterpolationParts
{
    internal static IEnumerable<InterpolationPart> Read(InterpolatedStringExpressionSyntax syntax, bool includeEmptyText = false)
    {
        if (syntax.StringStartToken.Text != "\"\"\"")
        {
            foreach (var part in syntax.Contents)
                yield return new(part, (part as InterpolatedStringTextSyntax)?.Token.ValueText);
            yield break;
        }

        // A non-whitespace marker makes a hole participate in indentation like
        // ordinary content. Choose a delimiter absent from every literal chunk.
        var text = syntax.Contents.OfType<InterpolatedStringTextSyntax>()
            .Select(t => t.Token.ValueText ?? string.Empty).ToArray();
        var marker = "\u0001\u0002";
        var discriminator = 0;
        while (text.Any(t => t.Contains(marker, StringComparison.Ordinal)))
            marker = "\u0001" + (++discriminator).ToString(System.Globalization.CultureInfo.InvariantCulture) + "\u0002";
        var raw = string.Concat(syntax.Contents.Select(part =>
            part is InterpolatedStringTextSyntax literal ? literal.Token.ValueText : marker));
        var chunks = TrimMultilineTemplate(raw).Split(marker, StringSplitOptions.None);
        var index = 0;
        foreach (var part in syntax.Contents)
        {
            if (part is InterpolatedStringTextSyntax)
            {
                if (includeEmptyText || chunks[index].Length != 0)
                    yield return new(part, chunks[index]);
            }
            else
            {
                yield return new(part, null);
                index++;
            }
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
