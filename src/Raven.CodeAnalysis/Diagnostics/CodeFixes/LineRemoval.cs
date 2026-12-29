using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class LineRemoval
{
    internal static TextSpan GetSpan(SourceText text, TextSpan span)
    {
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
}
