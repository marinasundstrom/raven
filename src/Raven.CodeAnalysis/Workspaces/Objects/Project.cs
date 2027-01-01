using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Represents a project within a <see cref="Solution"/>. Acts as a facade over
/// immutable <see cref="ProjectInfo"/> data and owns a set of <see cref="Document"/>s.
/// </summary>
public sealed class Project
{
    private readonly ProjectInfo _info;
    private readonly Solution _solution;
    private ImmutableDictionary<DocumentId, Document> _documentCache = ImmutableDictionary<DocumentId, Document>.Empty;
    private readonly ImmutableDictionary<DocumentId, DocumentInfo> _documentInfos;

    internal Project(ProjectInfo info, Solution solution)
    {
        _info = info ?? throw new ArgumentNullException(nameof(info));
        _solution = solution ?? throw new ArgumentNullException(nameof(solution));
        _documentInfos = info.Documents.ToImmutableDictionary(d => d.Id);
    }

    internal ProjectInfo Info => _info;

    /// <summary>The solution that contains this project.</summary>
    public Solution Solution => _solution;

    /// <summary>The identifier for this project.</summary>
    public ProjectId Id => _info.Id;

    /// <summary>The name of the project.</summary>
    public string Name => _info.Name;

    public string? PackageVersion => _info.PackageVersion;

    public IReadOnlyList<PackageReferenceInfo> PackageReferences => _info.PackageReferences;

    /// <summary>The current version of the project.</summary>
    public VersionStamp Version => _info.Version;

    /// <summary>The path to the project file on disk.</summary>
    public string? FilePath => _info.FilePath;

    /// <summary>The target framework for this project, if any.</summary>
    public string? TargetFramework => _info.TargetFramework;

    /// <summary>The compilation options for this project.</summary>
    public CompilationOptions? CompilationOptions => _info.CompilationOptions;

    /// <summary>The parse options applied to source documents in this project.</summary>
    public ParseOptions? ParseOptions => _info.ParseOptions;

    /// <summary>The explicit assembly name for this project, if any.</summary>
    public string? AssemblyName => _info.AssemblyName;

    /// <summary>Documentation emission settings for this project, if any.</summary>
    public ProjectDocumentationOptions? DocumentationOptions => _info.DocumentationOptions;

    /// <summary>The optional directory for emitted source-generator files.</summary>
    public string? CompilerGeneratedFilesOutputPath => _info.CompilerGeneratedFilesOutputPath;

    public Project WithCompilerGeneratedFilesOutputPath(string? path) =>
        Solution.WithCompilerGeneratedFilesOutputPath(Id, path).GetProject(Id)!;

    /// <summary>Evaluated raw embedded resources owned by this project.</summary>
    public IReadOnlyList<ProjectResourceInfo> EmbeddedResources => _info.EmbeddedResources;

    public Project WithEmbeddedResources(IEnumerable<ProjectResourceInfo> resources) =>
        Solution.WithEmbeddedResources(Id, resources).GetProject(Id)!;

    /// <summary>All documents in the project.</summary>
    public IEnumerable<Document> Documents => _info.Documents.Select(info => GetDocument(info.Id)!);

    /// <summary>Project-to-project references.</summary>
    public IReadOnlyList<ProjectReference> ProjectReferences => _info.ProjectReferences;

    /// <summary>Metadata references for this project.</summary>
    public IReadOnlyList<MetadataReference> MetadataReferences => _info.MetadataReferences;

    /// <summary>An analyzer references for this project.</summary>
    public IReadOnlyList<AnalyzerReference> AnalyzerReferences => _info.AnalyzerReferences;

    /// <summary>Source generator references for this project.</summary>
    public IReadOnlyList<GeneratorReference> GeneratorReferences => _info.GeneratorReferences;

    /// <summary>Macro references for this project.</summary>
    public IReadOnlyList<MacroReference> MacroReferences => _info.MacroReferences;

    /// <summary>Gets a document by its identifier.</summary>
    public Document? GetDocument(DocumentId id)
    {
        if (_documentCache.TryGetValue(id, out var doc))
            return doc;
        if (!_documentInfos.TryGetValue(id, out var info))
            return null;

        return ImmutableInterlocked.GetOrAdd(ref _documentCache, id, new Document(info, this));
    }

    /// <summary>
    /// Adds a new document to this project and returns the resulting <see cref="Document"/>.
    /// </summary>
    /// <remarks>
    /// The returned document belongs to a new <see cref="Solution"/> that contains the
    /// added document. To update a <see cref="Workspace"/>, apply the returned document's
    /// solution via <c>workspace.TryApplyChanges(document.Project.Solution)</c>.
    /// </remarks>
    public Document AddDocument(DocumentId id, string name, SourceText text, string? filePath = null)
    {
        if (id.ProjectId != Id)
            throw new ArgumentException("DocumentId must belong to this project", nameof(id));

        var newSolution = _solution.AddDocument(id, name, text, filePath);
        return newSolution.GetDocument(id)!;
    }

    /// <summary>
    /// Adds a new document with an automatically generated identifier.
    /// </summary>
    public Document AddDocument(string name, SourceText text, string? filePath = null)
    {
        var id = DocumentId.CreateNew(Id);
        return AddDocument(id, name, text, filePath);
    }

    /// <summary>
    /// Adds a metadata reference to this project and returns the resulting <see cref="Project"/>.
    /// </summary>
    public Project AddMetadataReference(MetadataReference metadataReference)
    {
        return Solution.AddMetadataReference(Id, metadataReference).GetProject(Id);
    }

    /// <summary>Replaces this project's metadata references.</summary>
    public Project WithMetadataReferences(IEnumerable<MetadataReference> metadataReferences)
    {
        return Solution.WithMetadataReferences(Id, metadataReferences).GetProject(Id)!;
    }

    /// <summary>Adds an analyzer reference to this project.</summary>
    public Project AddAnalyzerReference(AnalyzerReference analyzerReference)
    {
        return Solution.AddAnalyzerReference(Id, analyzerReference).GetProject(Id);
    }

    /// <summary>Adds a source generator reference to this project.</summary>
    public Project AddGeneratorReference(GeneratorReference generatorReference)
    {
        return Solution.AddGeneratorReference(Id, generatorReference).GetProject(Id);
    }

    public Project AddMacroReference(MacroReference macroReference)
    {
        return Solution.AddMacroReference(Id, macroReference).GetProject(Id);
    }

    /// <summary>
    /// Creates a new project with the specified <see cref="CompilationOptions"/>.
    /// </summary>
    public Project WithCompilationOptions(CompilationOptions? options)
    {
        var newSolution = Solution.WithCompilationOptions(Id, options);
        return newSolution.GetProject(Id)!;
    }

    public Project WithDocumentationOptions(ProjectDocumentationOptions? options)
    {
        var newSolution = Solution.WithDocumentationOptions(Id, options);
        return newSolution.GetProject(Id)!;
    }

    public Project WithParseOptions(ParseOptions? options)
    {
        var newSolution = Solution.WithParseOptions(Id, options);
        return newSolution.GetProject(Id)!;
    }

    internal Project AddDocument(DocumentInfo info)
    {
        var newInfos = _documentInfos.Add(info.Id, info);
        var newInfo = _info.WithDocuments(newInfos.Values).WithVersion(_info.Version.GetNewerVersion());
        return new Project(newInfo, _solution);
    }

    internal Project WithDocument(DocumentInfo info)
    {
        var newInfos = _documentInfos.SetItem(info.Id, info);
        var newInfo = _info.WithDocuments(newInfos.Values).WithVersion(_info.Version.GetNewerVersion());
        return new Project(newInfo, _solution);
    }
}
