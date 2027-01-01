using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

/// <summary>Immutable metadata about a project.</summary>
public sealed class ProjectInfo
{
    public ProjectInfo(
        ProjectAttributes attributes,
        IEnumerable<DocumentInfo> documents,
        IEnumerable<ProjectReference>? projectReferences = null,
        IEnumerable<MetadataReference>? metadataReferences = null,
        IEnumerable<MacroReference>? macroReferences = null,
        IEnumerable<AnalyzerReference>? analyzerReferences = null,
        string? filePath = null,
        string? targetFramework = null,
        CompilationOptions? compilationOptions = null,
        string? assemblyName = null,
        ProjectDocumentationOptions? documentationOptions = null,
        IEnumerable<GeneratorReference>? generatorReferences = null,
        ParseOptions? parseOptions = null,
        string? compilerGeneratedFilesOutputPath = null,
        IEnumerable<ProjectResourceInfo>? embeddedResources = null)
    {
        EmbeddedResources = embeddedResources?.ToImmutableArray() ?? [];
        Attributes = attributes;
        Documents = documents.ToImmutableArray();
        ProjectReferences = projectReferences?.ToImmutableArray() ?? ImmutableArray<ProjectReference>.Empty;
        MetadataReferences = metadataReferences?.ToImmutableArray() ?? ImmutableArray<MetadataReference>.Empty;
        MacroReferences = macroReferences?.ToImmutableArray() ?? ImmutableArray<MacroReference>.Empty;
        AnalyzerReferences = analyzerReferences?.ToImmutableArray() ?? ImmutableArray<AnalyzerReference>.Empty;
        GeneratorReferences = generatorReferences?.ToImmutableArray() ?? ImmutableArray<GeneratorReference>.Empty;
        FilePath = filePath;
        TargetFramework = targetFramework;
        CompilationOptions = compilationOptions;
        AssemblyName = assemblyName;
        DocumentationOptions = documentationOptions;
        ParseOptions = parseOptions?.Snapshot();
        CompilerGeneratedFilesOutputPath = compilerGeneratedFilesOutputPath;
    }

    private ProjectInfo(ProjectInfo source)
    {
        SdkSourcePaths = source.SdkSourcePaths;
        PackageVersion = source.PackageVersion;
        PackageReferences = source.PackageReferences;
        Attributes = source.Attributes;
        EmbeddedResources = source.EmbeddedResources;
        Documents = source.Documents;
        ProjectReferences = source.ProjectReferences;
        MetadataReferences = source.MetadataReferences;
        MacroReferences = source.MacroReferences;
        AnalyzerReferences = source.AnalyzerReferences;
        GeneratorReferences = source.GeneratorReferences;
        CompilationOptions = source.CompilationOptions;
        AssemblyName = source.AssemblyName;
        DocumentationOptions = source.DocumentationOptions;
        ParseOptions = source.ParseOptions;
        CompilerGeneratedFilesOutputPath = source.CompilerGeneratedFilesOutputPath;
        DefaultNamespace = source.DefaultNamespace;
        FilePath = source.FilePath;
        TargetFramework = source.TargetFramework;
    }

    public string? PackageVersion { get; private init; }
    public ImmutableArray<PackageReferenceInfo> PackageReferences { get; private init; } = [];

    internal ImmutableArray<string> SdkSourcePaths { get; private init; } = [];

    internal ProjectInfo WithProjectInputs(string? version, ImmutableArray<PackageReferenceInfo> references, ImmutableArray<string> sdkSources) =>
        new ProjectInfo(this) { PackageVersion = version, PackageReferences = references, SdkSourcePaths = sdkSources };

    public ProjectAttributes Attributes { get; private init; }
    public ProjectId Id => Attributes.Id;
    public string Name => Attributes.Name;
    public VersionStamp Version => Attributes.Version;

    public ImmutableArray<ProjectResourceInfo> EmbeddedResources { get; private init; }

    public ImmutableArray<DocumentInfo> Documents { get; private init; }

    public ImmutableArray<ProjectReference> ProjectReferences { get; private init; }
    public ImmutableArray<MetadataReference> MetadataReferences { get; private init; }
    public ImmutableArray<MacroReference> MacroReferences { get; private init; }
    public ImmutableArray<AnalyzerReference> AnalyzerReferences { get; private init; }
    public ImmutableArray<GeneratorReference> GeneratorReferences { get; private init; }
    public CompilationOptions? CompilationOptions { get; private init; }
    public string? AssemblyName { get; }
    public ProjectDocumentationOptions? DocumentationOptions { get; private init; }
    public ParseOptions? ParseOptions { get; private init; }
    public string? CompilerGeneratedFilesOutputPath { get; private init; }
    public string? DefaultNamespace { get; internal set; }
    public string? FilePath { get; }
    public string? TargetFramework { get; private init; }

    public ProjectInfo WithDocuments(IEnumerable<DocumentInfo> docs) =>
        new ProjectInfo(this) { Documents = docs.ToImmutableArray() };

    public ProjectInfo WithVersion(VersionStamp version) =>
        new ProjectInfo(this) { Attributes = Attributes with { Version = version } };

    public ProjectInfo WithProjectReferences(IEnumerable<ProjectReference> projectReferences) =>
        new ProjectInfo(this) { ProjectReferences = projectReferences.ToImmutableArray() };

    public ProjectInfo WithMetadataReferences(IEnumerable<MetadataReference> metadataReferences) =>
        new ProjectInfo(this) { MetadataReferences = metadataReferences.ToImmutableArray() };

    public ProjectInfo WithMacroReferences(IEnumerable<MacroReference> macroReferences) =>
        new ProjectInfo(this) { MacroReferences = macroReferences.ToImmutableArray() };

    public ProjectInfo WithCompilationOptions(CompilationOptions? compilationOptions) =>
        new ProjectInfo(this) { CompilationOptions = compilationOptions };

    public ProjectInfo WithAnalyzerReferences(IEnumerable<AnalyzerReference> analyzerReferences) =>
        new ProjectInfo(this) { AnalyzerReferences = analyzerReferences.ToImmutableArray() };

    public ProjectInfo WithGeneratorReferences(IEnumerable<GeneratorReference> generatorReferences) =>
        new ProjectInfo(this) { GeneratorReferences = generatorReferences.ToImmutableArray() };

    public ProjectInfo WithTargetFramework(string? targetFramework) =>
        new ProjectInfo(this) { TargetFramework = targetFramework };

    public ProjectInfo WithDocumentationOptions(ProjectDocumentationOptions? documentationOptions) =>
        new ProjectInfo(this) { DocumentationOptions = documentationOptions };

    public ProjectInfo WithParseOptions(ParseOptions? parseOptions) =>
        new ProjectInfo(this)
        {
            Documents = Documents.Select(static document => document.WithParseOptionsChanged()).ToImmutableArray(),
            ParseOptions = parseOptions?.Snapshot()
        };

    public ProjectInfo WithCompilerGeneratedFilesOutputPath(string? path) =>
        new ProjectInfo(this) { CompilerGeneratedFilesOutputPath = path };

    public ProjectInfo WithEmbeddedResources(IEnumerable<ProjectResourceInfo> resources) =>
        new ProjectInfo(this) { EmbeddedResources = resources.ToImmutableArray() };

    public sealed record ProjectAttributes(ProjectId Id, string Name, VersionStamp Version);
}
