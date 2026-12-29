using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>Immutable metadata about a document (file path, name, etc.).</summary>
public sealed class DocumentInfo
{
    private SyntaxTree? _syntaxTree;

    public DocumentInfo(DocumentAttributes attributes)
        : this(attributes, syntaxTree: null)
    {
    }

    private DocumentInfo(DocumentAttributes attributes, SyntaxTree? syntaxTree)
    {
        Attributes = attributes;
        _syntaxTree = syntaxTree;
    }

    public DocumentAttributes Attributes { get; }

    public DocumentId Id => Attributes.Id;
    public string Name => Attributes.Name;
    public SourceText Text => Attributes.Text;
    public VersionStamp Version => Attributes.Version;
    public string? FilePath => Attributes.FilePath;

    /// <summary>Factory helper for convenience.</summary>
    public static DocumentInfo Create(DocumentId id, string name, SourceText text, string? filePath = null) =>
        new(new DocumentAttributes(id, name, text, VersionStamp.Create(), filePath));

    public DocumentInfo WithText(SourceText newText)
    {
        var updatedAttributes = Attributes.WithText(newText);
        if (ReferenceEquals(updatedAttributes, Attributes))
            return this;

        var updatedSyntaxTree = Volatile.Read(ref _syntaxTree)?.WithChangedText(newText);
        return new DocumentInfo(updatedAttributes, updatedSyntaxTree);
    }

    public DocumentInfo WithName(string newName) => WithAttributes(Attributes.WithName(newName));

    public DocumentInfo WithFilePath(string? newPath) => WithAttributes(Attributes.WithFilePath(newPath));

    private DocumentInfo WithAttributes(DocumentAttributes updated) =>
        ReferenceEquals(updated, Attributes) ? this : new DocumentInfo(updated);

    internal DocumentInfo WithParseOptionsChanged()
        => new(Attributes with { Version = Attributes.Version.GetNewerVersion() });

    internal SyntaxTree? GetOrCreateSyntaxTree(Func<SyntaxTree?> factory)
    {
        if (Volatile.Read(ref _syntaxTree) is { } tree)
            return tree;

        var created = factory();
        return Interlocked.CompareExchange(ref _syntaxTree, created, null) ?? created;
    }

    /// <summary>Record that actually stores the data. Immutable for structural sharing.</summary>
    public sealed record DocumentAttributes(
        DocumentId Id,
        string Name,
        SourceText Text,
        VersionStamp Version,
        string? FilePath)
    {
        public DocumentAttributes WithText(SourceText text) =>
            text == Text ? this : this with { Text = text, Version = Version.GetNewerVersion() };
        public DocumentAttributes WithName(string name) =>
            name == Name ? this : this with { Name = name, Version = Version.GetNewerVersion() };
        public DocumentAttributes WithFilePath(string? path) =>
            path == FilePath ? this : this with { FilePath = path, Version = Version.GetNewerVersion() };
    }
}
