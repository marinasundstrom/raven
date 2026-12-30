using System;

using OmniSharp.Extensions.LanguageServer.Protocol.Models;

using Raven.CodeAnalysis.Text;

using LspRange = OmniSharp.Extensions.LanguageServer.Protocol.Models.Range;

namespace Raven.LanguageServer;

internal static class PositionHelper
{
    public static int ToOffset(SourceText text, Position position)
    {
        var lines = text.GetLines();
        var line = lines[Math.Clamp(position.Line, 0, lines.Count - 1)];
        return line.Start + Math.Clamp(position.Character, 0, line.EndIncludingLineBreak - line.Start);
    }

    public static LspRange ToRange(SourceText text, TextSpan span)
    {
        var start = ToPosition(text, span.Start);
        return new LspRange(start, ToPosition(text, span.End));
    }

    public static Position ToPosition(SourceText text, int offset)
    {
        var (line, column) = text.GetLineAndColumn(offset);
        return new Position(line - 1, column - 1);
    }
}
