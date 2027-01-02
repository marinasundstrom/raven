using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis;

/// <summary>Loads MSBuild and TOML projects through a shared workspace and target resolver.</summary>
public class RavenProjectSystemService : IProjectSystemService
{
    private readonly RavenProjectConventions _conventions;
    private readonly IProjectMetadataProvider? _metadataProvider;
    private readonly bool _resolvePackageReferences;
    private readonly bool _allowPackageRestore;
    private readonly string? _requestedConfiguration;
    private readonly string? _requestedTargetFramework;
    private readonly bool? _useHostFrameworkReferences;
    private readonly ProjectReferenceLoadMode _projectReferenceLoadMode;
    private readonly string[] _compilerSupportReferencePaths;
    private readonly ProjectSystemPerformanceInstrumentation _performanceInstrumentation;
    private readonly MsBuildProjectEvaluationCache _evaluationCache;
    private readonly MsBuildMetadataProjectGraph _metadataGraph;

    public RavenProjectSystemService()
        : this(RavenProjectConventions.Default, resolvePackageReferences: true)
    {
    }

    public RavenProjectSystemService(RavenProjectConventions conventions)
        : this(conventions, resolvePackageReferences: true)
    {
    }

    public RavenProjectSystemService(RavenProjectConventions conventions, bool resolvePackageReferences)
        : this(
            conventions,
            resolvePackageReferences,
            requestedConfiguration: null,
            requestedTargetFramework: null,
            useHostFrameworkReferences: null,
            compilerSupportReferencePaths: null,
            allowPackageRestore: true)
    {
    }

    public RavenProjectSystemService(
        RavenProjectConventions conventions,
        bool resolvePackageReferences,
        ProjectSystemPerformanceInstrumentation performanceInstrumentation)
        : this(
            conventions,
            resolvePackageReferences,
            requestedConfiguration: null,
            requestedTargetFramework: null,
            useHostFrameworkReferences: null,
            compilerSupportReferencePaths: null,
            allowPackageRestore: true,
            projectReferenceLoadMode: ProjectReferenceLoadMode.Source,
            performanceInstrumentation: performanceInstrumentation)
    {
    }

    public RavenProjectSystemService(
        RavenProjectConventions conventions,
        bool resolvePackageReferences,
        string? requestedConfiguration,
        string? requestedTargetFramework,
        bool? useHostFrameworkReferences = null,
        IEnumerable<string>? compilerSupportReferencePaths = null,
        bool allowPackageRestore = true,
        ProjectReferenceLoadMode projectReferenceLoadMode = ProjectReferenceLoadMode.Source,
        IProjectMetadataProvider? metadataProvider = null)
        : this(
            conventions,
            resolvePackageReferences,
            requestedConfiguration,
            requestedTargetFramework,
            useHostFrameworkReferences,
            compilerSupportReferencePaths,
            allowPackageRestore,
            projectReferenceLoadMode,
            new ProjectSystemPerformanceInstrumentation(), metadataProvider)
    {
    }

    private RavenProjectSystemService(
        RavenProjectConventions conventions,
        bool resolvePackageReferences,
        string? requestedConfiguration,
        string? requestedTargetFramework,
        bool? useHostFrameworkReferences,
        IEnumerable<string>? compilerSupportReferencePaths,
        bool allowPackageRestore,
        ProjectReferenceLoadMode projectReferenceLoadMode,
        ProjectSystemPerformanceInstrumentation performanceInstrumentation,
        IProjectMetadataProvider? metadataProvider = null)
    {
        _metadataProvider = metadataProvider;
        _conventions = conventions ?? throw new ArgumentNullException(nameof(conventions));
        _resolvePackageReferences = resolvePackageReferences;
        _allowPackageRestore = allowPackageRestore;
        _requestedConfiguration = requestedConfiguration;
        _requestedTargetFramework = requestedTargetFramework;
        _useHostFrameworkReferences = useHostFrameworkReferences;
        _projectReferenceLoadMode = projectReferenceLoadMode;
        _performanceInstrumentation = performanceInstrumentation;
        _evaluationCache = new(_conventions, performanceInstrumentation, metadataProvider);
        _metadataGraph = new(_evaluationCache, metadataProvider, requestedTargetFramework, requestedConfiguration);
        _compilerSupportReferencePaths = compilerSupportReferencePaths?
            .Where(static path => !string.IsNullOrWhiteSpace(path))
            .Select(Path.GetFullPath)
            .Where(File.Exists)
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToArray() ?? [];
    }

    public ProjectSystemPerformanceInstrumentation PerformanceInstrumentation => _performanceInstrumentation;

    public bool CanOpenProject(string projectFilePath)
        => ProjectFileEvaluation.CanOpenProject(projectFilePath);

    /// <summary>Validates an explicit metadata project graph and returns dependency-first project paths.
    /// This evaluates projects only; it neither builds nor loads their artifacts.</summary>
    public IReadOnlyList<string> GetMetadataProjectBuildOrder(string projectFilePath)
        => _metadataGraph.GetBuildOrder(projectFilePath);

    public IReadOnlyList<string> GetMetadataInputPaths(string projectFilePath)
        => _metadataGraph.GetInputPaths(projectFilePath);

    internal EvaluatedProject GetEvaluatedProject(string projectFilePath)
        => _evaluationCache.Evaluate(projectFilePath, _requestedTargetFramework, _requestedConfiguration);

    public IReadOnlyList<string> GetProjectReferencePaths(string projectFilePath)
    {
        return GetEvaluatedProject(projectFilePath).ProjectReferencePaths;
    }

    public ProjectId OpenProject(Workspace workspace, string projectFilePath)
    {
        if (workspace is not RavenWorkspace raven)
            throw new NotSupportedException("Project persistence requires a RavenWorkspace.");

        var loader = new MsBuildProjectLoader(
            _conventions, _evaluationCache, _metadataGraph, _metadataProvider,
            _resolvePackageReferences, _allowPackageRestore, _useHostFrameworkReferences,
            _compilerSupportReferencePaths, _projectReferenceLoadMode, raven.DefaultTargetFramework,
            raven.GetFrameworkReferences,
            (path, owner, plugin) => TomlProjectReader.IsToml(path) || string.Equals(Path.GetExtension(path), ".rvnproj", StringComparison.OrdinalIgnoreCase)
                ? MsBuildCompilerPluginBuilder.BuildRaven(path, plugin, owner.TargetFramework ?? raven.DefaultTargetFramework,
                    framework => OpenPluginProject(path, plugin, framework, owner.TargetFramework ?? raven.DefaultTargetFramework))
                : MsBuildCompilerPluginBuilder.BuildManaged(path, plugin));
        return loader.Open(workspace, projectFilePath, _requestedTargetFramework, _requestedConfiguration);
    }

    public void SaveProject(Project project, string filePath)
    {
        ArgumentNullException.ThrowIfNull(project);
        if (TomlProjectReader.IsToml(filePath) || TomlProjectReader.IsToml(project.FilePath))
            throw new NotSupportedException("TOML project manifests are read-only in the workspace.");

        var preserveReferences = _projectReferenceLoadMode == ProjectReferenceLoadMode.Metadata;
        if (!preserveReferences && _metadataProvider is not null && File.Exists(project.FilePath))
        {
            MsBuildLocatorRegistration.EnsureRegistered();
            var evaluation = _evaluationCache.Evaluate(project.FilePath, _requestedTargetFramework, _requestedConfiguration);
            preserveReferences = string.Equals(evaluation.TargetProperties.GetValueOrDefault("RavenMetadataFormat"),
                _metadataProvider.MetadataFormat, StringComparison.OrdinalIgnoreCase);
        }

        MsBuildProjectWriter.Save(project, filePath, preserveReferences);
    }

    private Project OpenPluginProject(string projectFilePath, EvaluatedProject macroEvaluation,
        string effectiveTargetFramework, string defaultFramework)
    {
        var macroProjectSystem = new RavenProjectSystemService(
            _conventions,
            resolvePackageReferences: true,
            requestedConfiguration: macroEvaluation.Configuration,
            requestedTargetFramework: effectiveTargetFramework,
            useHostFrameworkReferences: null,
            compilerSupportReferencePaths: _compilerSupportReferencePaths,
            allowPackageRestore: true,
            projectReferenceLoadMode: ProjectReferenceLoadMode.Source,
            performanceInstrumentation: _performanceInstrumentation);
        macroProjectSystem._evaluationCache.Seed(
            projectFilePath,
            macroEvaluation.TargetFramework,
            macroEvaluation.Configuration,
            macroEvaluation);
        var macroWorkspace = RavenWorkspace.Create(
            targetFramework: defaultFramework,
            projectSystemService: macroProjectSystem);

        var macroProjectId = macroWorkspace.OpenProject(projectFilePath);
        return macroWorkspace.CurrentSolution.GetProject(macroProjectId)!;
    }
}
