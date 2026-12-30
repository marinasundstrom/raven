using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Provides syntax tree parsing for documents. Only files with recognised Raven
/// source extensions are parsed; others return <c>null</c>.
/// </summary>
public class SyntaxTreeProvider
{
    public ParseOptions ParseOptions { get; set; } = new ParseOptions();

    /// <summary>Determines whether the specified document supports a syntax tree.</summary>
    public virtual bool SupportsSyntaxTree(string name, string? filePath = null)
        => RavenFileExtensions.HasRavenExtension(filePath ?? name);

    /// <summary>Determines whether the specified document supports a semantic model.</summary>
    public virtual bool SupportsSemanticModel(string name, string? filePath = null)
        => SupportsSyntaxTree(name, filePath);

    /// <summary>
    /// Attempts to parse a <see cref="SyntaxTree"/> for the specified document
    /// name and text. Non-Raven files return <c>null</c>.
    /// </summary>
    public virtual SyntaxTree? TryParse(
        string name,
        SourceText text,
        string? filePath = null,
        ParseOptions? parseOptions = null)
    {
        if (!SupportsSyntaxTree(name, filePath))
            return null;

        var path = filePath ?? name;
        return SyntaxTree.ParseText(text, parseOptions ?? ParseOptions, path: path);
    }
}
