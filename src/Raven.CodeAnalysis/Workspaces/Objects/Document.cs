using System;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Represents a source document within a project. Acts as a facade over immutable
/// <see cref="DocumentInfo"/> data and is owned by a <see cref="Project"/>.
/// </summary>
public sealed class Document
{
    private readonly DocumentInfo _info;
    private readonly Project _project;
    private SyntaxTree? _syntaxTree;

    internal Document(DocumentInfo info, Project project)
    {
        _info = info ?? throw new ArgumentNullException(nameof(info));
        _project = project ?? throw new ArgumentNullException(nameof(project));
    }

    /// <summary>The project that contains this document.</summary>
    public Project Project => _project;

    /// <summary>The solution that owns this document.</summary>
    public Solution Solution => _project.Solution;

    /// <summary>The identifier for this document.</summary>
    public DocumentId Id => _info.Id;

    /// <summary>The name of the document.</summary>
    public string Name => _info.Name;

    /// <summary>The path to the document on disk if any.</summary>
    public string? FilePath => _info.FilePath;

    /// <summary>The current version of the text.</summary>
    public VersionStamp Version => _info.Version;

    internal SourceText Text => _info.Text;

    internal DocumentInfo Info => _info;

    /// <summary>Indicates whether this document can produce a syntax tree.</summary>
    public bool SupportsSyntaxTree =>
        Solution.Services.SyntaxTreeProvider.SupportsSyntaxTree(Name, FilePath);

    /// <summary>Indicates whether this document can produce a semantic model.</summary>
    public bool SupportsSemanticModel =>
        Solution.Services.SyntaxTreeProvider.SupportsSemanticModel(Name, FilePath);

    internal SyntaxTree? SyntaxTree
    {
        get
        {
            _syntaxTree ??= _info.GetOrCreateSyntaxTree(() =>
                Solution.Services.SyntaxTreeProvider.TryParse(
                    Name,
                    Text,
                    FilePath,
                    Project.ParseOptions));
            return _syntaxTree;
        }
    }

    /// <summary>Asynchronously gets the text of the document.</summary>
    public Task<SourceText> GetTextAsync(CancellationToken cancellationToken = default)
        => Task.FromResult(Text);

    /// <summary>Asynchronously gets the version of the document's text.</summary>
    public Task<VersionStamp> GetTextVersionAsync(CancellationToken cancellationToken = default)
        => Task.FromResult(Version);

    /// <summary>Asynchronously gets the syntax tree of the document, if any.</summary>
    public Task<SyntaxTree?> GetSyntaxTreeAsync(CancellationToken cancellationToken = default)
        => Task.FromResult(SyntaxTree);

    /// <summary>Asynchronously gets the semantic model for this document, if supported.</summary>
    public Task<SemanticModel?> GetSemanticModelAsync(CancellationToken cancellationToken = default)
        => Task.FromResult(GetSemanticModelCore(null, cancellationToken));

    /// <summary>
    /// Asynchronously gets the semantic model that owns an authored position in
    /// this document.
    /// </summary>
    /// <remarks>
    /// For a document containing declaration-granular local macros, positions
    /// inside a direct macro declaration or a declaration marked with
    /// <see cref="LocalMacroAttribute"/>
    /// resolve through the compile-time macro projection. Other positions
    /// resolve through the consumer projection. Query nodes from the returned
    /// model's <see cref="SemanticModel.SyntaxTree"/>.
    /// </remarks>
    public Task<SemanticModel?> GetSemanticModelAsync(
        int position,
        CancellationToken cancellationToken = default)
    {
        if ((uint)position > (uint)Text.Length)
            throw new ArgumentOutOfRangeException(nameof(position));

        return Task.FromResult(GetSemanticModelCore(position, cancellationToken));
    }

    /// <summary>Asynchronously gets the expanded syntax root for this document, if supported.</summary>
    public Task<CompilationUnitSyntax?> GetExpandedSyntaxRootAsync(CancellationToken cancellationToken = default)
        => Task.FromResult(GetSemanticModelCore(null, cancellationToken)?.GetExpandedRoot(cancellationToken));

    private SemanticModel? GetSemanticModelCore(int? position, CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();

        // Resolve the tree and the project from the same snapshot, even for a stale facade.
        var workspace = Solution.Workspace;
        var document = workspace is null ? this : workspace.CurrentSolution.GetDocument(Id);
        if (document is null || !document.SupportsSemanticModel || document.SyntaxTree is not { } tree)
            return null;

        var compilation = (workspace ?? new AdhocWorkspace(Solution.Services)).GetCompilation(document.Project);
        cancellationToken.ThrowIfCancellationRequested();
        if (position is { } authoredPosition)
            return compilation.GetSemanticModel(tree, authoredPosition);

        if (compilation.TryGetSemanticModel(tree, out var model))
            return model;

        // A mixed document defaults to the consumer projection, just as in diagnostics.
        var projections = compilation.GetDocumentSemanticTrees(tree);
        return projections.IsEmpty ? null : compilation.GetSemanticModel(projections[0]);
    }

    /// <summary>Creates a new document with updated text using the owning solution.</summary>
    public Document WithText(SourceText newText)
    {
        if (newText is null) throw new ArgumentNullException(nameof(newText));
        var newSolution = Solution.WithDocumentText(Id, newText);
        return newSolution.GetDocument(Id)!;
    }

    /// <summary>Creates a new document with the specified syntax root.</summary>
    public Document WithSyntaxRoot(SyntaxNode root)
    {
        if (root is null) throw new ArgumentNullException(nameof(root));

        if (!SupportsSyntaxTree)
            throw new NotSupportedException("This document does not support syntax trees.");

        var tree = root.SyntaxTree ?? SyntaxTree.Create((CompilationUnitSyntax)root, encoding: Text.Encoding, filePath: FilePath);
        var text = tree.GetText() ?? SourceText.From(root.ToFullString());
        var newSolution = Solution.WithDocumentText(Id, text);
        var newDoc = newSolution.GetDocument(Id)!;
        newDoc._syntaxTree = tree;
        return newDoc;
    }

    /// <summary>Gets the text changes between this document and the specified old document.</summary>
    public Task<IReadOnlyList<TextChange>> GetTextChangesAsync(Document oldDocument, CancellationToken cancellationToken = default)
    {
        if (oldDocument is null) throw new ArgumentNullException(nameof(oldDocument));
        var changes = Text.GetTextChanges(oldDocument.Text);
        return Task.FromResult(changes);
    }
}
