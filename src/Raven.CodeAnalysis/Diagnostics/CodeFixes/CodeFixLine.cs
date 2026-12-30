using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

internal static class CodeFixLine
{
    internal static int GetLineStart(SourceText text, int position) =>
        position - text.GetLineAndColumn(position).column + 1;

    internal static int GetIndentEnd(SourceText text, int start, int end)
    {
        var index = start;
        while (index < end && text[index] is ' ' or '\t')
            index++;
        return index;
    }

    internal static string GetNewline(SourceText text, int line)
    {
        if (line > 0)
        {
            if (text[line - 1] == '\r')
                return "\r";
            return line > 1 && text[line - 2] == '\r' ? "\r\n" : "\n";
        }

        var index = 0;
        while (index < text.Length && text[index] is not ('\r' or '\n'))
            index++;
        if (index == text.Length || text[index] == '\n')
            return "\n";
        return index + 1 < text.Length && text[index + 1] == '\n' ? "\r\n" : "\r";
    }
}
