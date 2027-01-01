using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal readonly record struct EvaluatedProject(
    string Name,
    string AssemblyName,
    string? TargetFramework,
    string Configuration,
    string OutputDirectory,
    string OutputPath,
    CompilationOptions CompilationOptions,
    ImmutableArray<DocumentInfo> Documents,
    ImmutableArray<ProjectResourceInfo> EmbeddedResources,
    ImmutableArray<string> MetadataReferencePaths,
    ImmutableArray<string> ProjectReferencePaths,
    ImmutableArray<string> AnalyzerReferencePaths,
    ImmutableArray<string> GeneratorReferencePaths,
    ImmutableArray<PackageReferenceInfo> PackageReferences,
    ImmutableArray<FrameworkReferenceInfo> FrameworkReferences,
    ProjectPreludeOptions PreludeOptions,
    string GeneratedSourceDirectory,
    ProjectDocumentationOptions DocumentationOptions,
    bool IsCompilerPlugin,
    ParseOptions ParseOptions,
    bool HasNetCoreReference,
    bool UseHostFrameworkReferences,
    bool EnableWindowsTargeting,
    ImmutableArray<string> EvaluationInputPaths,
    string? CompilerGeneratedFilesOutputPath,
    ImmutableDictionary<string, string> TargetProperties)
{
    internal bool SdkResolved { get; init; }
    internal string? PackageVersion { get; init; }
    internal ImmutableArray<string> SdkSourcePaths { get; init; } = [];
    internal ImmutableArray<string> SdkInputPaths { get; init; } = [];
}
