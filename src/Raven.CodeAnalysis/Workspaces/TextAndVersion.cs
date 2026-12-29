using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

public sealed class TextAndVersion(SourceText text, VersionStamp version, string? filePath = null)
{
    public SourceText Text { get; set; } = text;

    public VersionStamp Version { get; set; } = version;

    public string? FilePath { get; set; } = filePath;
}
