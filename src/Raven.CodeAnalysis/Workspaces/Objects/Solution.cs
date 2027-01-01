using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

/// <summary>
/// Immutable representation of a set of projects and documents. Acts as a facade
/// over <see cref="SolutionInfo"/> data and lazily creates <see cref="Project"/>
/// instances on demand.
/// </summary>
public sealed class Solution
{
    private readonly SolutionInfo _info;
    private readonly ImmutableDictionary<ProjectId, ProjectInfo> _projectInfos;
    private ImmutableDictionary<ProjectId, Project> _projectCache = ImmutableDictionary<ProjectId, Project>.Empty;

    public Solution(HostServices services, Workspace? workspace = null)
        : this(new SolutionInfo(new SolutionInfo.SolutionAttributes(SolutionId.CreateNew(), string.Empty, VersionStamp.Create()), ImmutableArray<ProjectInfo>.Empty), services, workspace, ImmutableDictionary<ProjectId, ProjectInfo>.Empty)
    {
    }

    private Solution(SolutionInfo info, HostServices services, Workspace? workspace, ImmutableDictionary<ProjectId, ProjectInfo> projectInfos)
    {
        _info = info;
        Services = services;
        Workspace = workspace;
        _projectInfos = projectInfos;
    }

    internal Solution WithWorkspace(Workspace workspace)
        => new(_info, workspace.Services, workspace, _projectInfos);

    public SolutionId Id => _info.Id;
    public VersionStamp Version => _info.Version;
    public HostServices Services { get; }
    public Workspace? Workspace { get; }

    public IEnumerable<Project> Projects => _projectInfos.Values.Select(info => GetProject(info.Id)!);

    public Project? GetProject(ProjectId id)
    {
        if (_projectCache.TryGetValue(id, out var project))
            return project;
        if (!_projectInfos.TryGetValue(id, out var info))
            return null;

        return ImmutableInterlocked.GetOrAdd(ref _projectCache, id, new Project(info, this));
    }

    public Document? GetDocument(DocumentId id) => GetProject(id.ProjectId)?.GetDocument(id);

    /// <summary>Adds a new project with the specified name.</summary>
    public Solution AddProject(string name, string? filePath = null, string? assemblyName = null, CompilationOptions? compilationOptions = null, ProjectDocumentationOptions? documentationOptions = null, ParseOptions? parseOptions = null)
    {
        var projectId = ProjectId.CreateNew(Id);
        return AddProject(projectId, name, filePath, assemblyName, compilationOptions, documentationOptions, parseOptions);
    }

    /// <summary>Adds a new project with the specified id and name.</summary>
    public Solution AddProject(ProjectId id, string name, string? filePath = null, string? assemblyName = null, CompilationOptions? compilationOptions = null, ProjectDocumentationOptions? documentationOptions = null, ParseOptions? parseOptions = null)
    {
        if (_projectInfos.ContainsKey(id)) return this;
        var projAttr = new ProjectInfo.ProjectAttributes(id, name, VersionStamp.Create());
        var projInfo = new ProjectInfo(projAttr, Array.Empty<DocumentInfo>(), filePath: filePath, analyzerReferences: null, macroReferences: null, targetFramework: null, compilationOptions: compilationOptions, assemblyName: assemblyName, documentationOptions: documentationOptions, parseOptions: parseOptions);
        var newInfos = _projectInfos.Add(id, projInfo);
        return WithProjects(newInfos);
    }

    /// <summary>Removes the project with the specified identifier.</summary>
    public Solution RemoveProject(ProjectId id)
    {
        if (!_projectInfos.ContainsKey(id))
            return this;
        var newInfos = _projectInfos.Remove(id);
        return WithProjects(newInfos);
    }

    /// <summary>Adds a new document to the specified project.</summary>
    public Solution AddDocument(DocumentId id, string name, SourceText text, string? filePath = null)
    {
        if (!_projectInfos.TryGetValue(id.ProjectId, out var projInfo))
            throw new InvalidOperationException("Project not found");
        var docInfo = DocumentInfo.Create(id, name, text, filePath);
        projInfo = projInfo.WithDocuments(projInfo.Documents.Add(docInfo));
        return WithProject(projInfo);
    }

    /// <summary>Creates a new solution with updated text for the specified document.</summary>
    public Solution WithDocumentText(DocumentId id, SourceText newText)
    {
        if (!_projectInfos.TryGetValue(id.ProjectId, out var projInfo))
            throw new InvalidOperationException("Project not found");
        var docInfo = projInfo.Documents.FirstOrDefault(d => d.Id == id) ?? throw new InvalidOperationException("Document not found");
        var updatedDoc = docInfo.WithText(newText);
        var updatedDocs = projInfo.Documents.Replace(docInfo, updatedDoc);
        projInfo = projInfo.WithDocuments(updatedDocs);
        return WithProject(projInfo);
    }

    /// <summary>Removes a document from the specified project.</summary>
    public Solution RemoveDocument(DocumentId id)
    {
        if (!_projectInfos.TryGetValue(id.ProjectId, out var projInfo))
            return this;
        var docInfo = projInfo.Documents.FirstOrDefault(d => d.Id == id);
        if (docInfo is null)
            return this;
        var updatedDocs = projInfo.Documents.Remove(docInfo);
        projInfo = projInfo.WithDocuments(updatedDocs);
        return WithProject(projInfo);
    }

    /// <summary>Replaces an existing document with the given instance.</summary>
    public Solution WithDocument(Document document)
    {
        if (document is null) throw new ArgumentNullException(nameof(document));
        var id = document.Id;
        if (!_projectInfos.TryGetValue(id.ProjectId, out var projInfo))
            throw new InvalidOperationException("Project not found");
        var previous = projInfo.Documents.FirstOrDefault(d => d.Id == id) ?? throw new InvalidOperationException("Document not found");
        var info = document.Info;
        var updatedDocs = projInfo.Documents.Replace(previous, info);
        projInfo = projInfo.WithDocuments(updatedDocs);
        return WithProject(projInfo);
    }

    /// <summary>Adds a metadata reference to the specified project.</summary>
    public Solution AddMetadataReference(ProjectId projectId, MetadataReference reference)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        var updatedRefs = projInfo.MetadataReferences.Add(reference);
        projInfo = projInfo.WithMetadataReferences(updatedRefs);
        return WithProject(projInfo);
    }

    /// <summary>Replaces the metadata references for the specified project.</summary>
    public Solution WithMetadataReferences(ProjectId projectId, IEnumerable<MetadataReference> references)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo.WithMetadataReferences(references);
        return WithProject(projInfo);
    }

    /// <summary>Adds a project reference to the specified project.</summary>
    public Solution AddProjectReference(ProjectId projectId, ProjectReference reference)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");
        if (!_projectInfos.ContainsKey(reference.ProjectId))
            throw new InvalidOperationException("Referenced project not found");

        if (projInfo.ProjectReferences.Contains(reference))
            return this;

        var updatedRefs = projInfo.ProjectReferences.Add(reference);
        projInfo = projInfo.WithProjectReferences(updatedRefs);
        return WithProject(projInfo);
    }

    public Solution WithCompilationOptions(ProjectId projectId, CompilationOptions? compilationOptions)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo.WithCompilationOptions(compilationOptions);
        return WithProject(projInfo);
    }

    public Solution WithDocumentationOptions(ProjectId projectId, ProjectDocumentationOptions? documentationOptions)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo
            .WithDocumentationOptions(documentationOptions);
        return WithProject(projInfo);
    }

    public Solution WithCompilerGeneratedFilesOutputPath(ProjectId projectId, string? path)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo
            .WithCompilerGeneratedFilesOutputPath(path);
        return WithProject(projInfo);
    }

    public Solution WithEmbeddedResources(ProjectId projectId, IEnumerable<ProjectResourceInfo> resources)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo
            .WithEmbeddedResources(resources);
        return WithProject(projInfo);
    }

    public Solution WithParseOptions(ProjectId projectId, ParseOptions? parseOptions)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo
            .WithParseOptions(parseOptions);
        return WithProject(projInfo);
    }

    public Solution WithTargetFramework(ProjectId projectId, string? targetFramework)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo
            .WithTargetFramework(targetFramework);
        return WithProject(projInfo);
    }

    /// <summary>Adds an analyzer reference to the specified project.</summary>
    public Solution AddAnalyzerReference(ProjectId projectId, AnalyzerReference reference)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        var updated = projInfo.AnalyzerReferences.Add(reference);
        projInfo = projInfo.WithAnalyzerReferences(updated);
        return WithProject(projInfo);
    }

    /// <summary>Adds a source generator reference to the specified project.</summary>
    public Solution AddGeneratorReference(ProjectId projectId, GeneratorReference reference)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        var updated = projInfo.GeneratorReferences.Add(reference);
        projInfo = projInfo.WithGeneratorReferences(updated);
        return WithProject(projInfo);
    }

    public Solution WithGeneratorReferences(ProjectId projectId, IEnumerable<GeneratorReference> references)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo.WithGeneratorReferences(references);
        return WithProject(projInfo);
    }

    public Solution AddMacroReference(ProjectId projectId, MacroReference reference)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        var updated = projInfo.MacroReferences.Add(reference);
        projInfo = projInfo.WithMacroReferences(updated);
        return WithProject(projInfo);
    }

    public Solution WithMacroReferences(ProjectId projectId, IEnumerable<MacroReference> references)
    {
        if (!_projectInfos.TryGetValue(projectId, out var projInfo))
            throw new InvalidOperationException("Project not found");

        projInfo = projInfo.WithMacroReferences(references);
        return WithProject(projInfo);
    }

    internal Solution WithProjectInputs(ProjectId id, string? version, ImmutableArray<PackageReferenceInfo> references, ImmutableArray<string> sdkSources) =>
        WithProject(_projectInfos[id].WithProjectInputs(version, references, sdkSources));

    private Solution WithProject(ProjectInfo project)
    {
        var updated = project.WithVersion(project.Version.GetNewerVersion());
        return WithProjects(_projectInfos.SetItem(updated.Id, updated));
    }

    private Solution WithProjects(ImmutableDictionary<ProjectId, ProjectInfo> projects)
    {
        var info = _info.WithProjects(projects.Values).WithVersion(_info.Version.GetNewerVersion());
        return new Solution(info, Services, Workspace, projects);
    }
}
