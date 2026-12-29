using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

public enum ProjectReferenceLoadMode
{
    Source,
    Metadata
}

public sealed class MsBuildProjectSystemService : IProjectSystemService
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

    public MsBuildProjectSystemService()
        : this(RavenProjectConventions.Default, resolvePackageReferences: true)
    {
    }

    public MsBuildProjectSystemService(RavenProjectConventions conventions)
        : this(conventions, resolvePackageReferences: true)
    {
    }

    public MsBuildProjectSystemService(RavenProjectConventions conventions, bool resolvePackageReferences)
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

    public MsBuildProjectSystemService(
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

    public MsBuildProjectSystemService(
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

    private MsBuildProjectSystemService(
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
        _evaluationCache = new(_conventions, performanceInstrumentation);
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
        => MsBuildProjectEvaluator.CanOpenProject(projectFilePath);

    /// <summary>Validates an explicit metadata project graph and returns dependency-first project paths.
    /// This evaluates projects only; it neither builds nor loads their artifacts.</summary>
    public IReadOnlyList<string> GetMetadataProjectBuildOrder(string projectFilePath)
        => _metadataGraph.GetBuildOrder(projectFilePath);

    public IReadOnlyList<string> GetMetadataInputPaths(string projectFilePath)
        => _metadataGraph.GetInputPaths(projectFilePath);

    public IReadOnlyList<string> GetProjectReferencePaths(string projectFilePath)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        return _evaluationCache.Evaluate(projectFilePath, _requestedTargetFramework, _requestedConfiguration).ProjectReferencePaths;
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
            (path, owner, plugin) => string.Equals(Path.GetExtension(path), ".rvnproj", StringComparison.OrdinalIgnoreCase)
                ? BuildRavenCompilerPluginProject(path, owner, raven)
                : BuildManagedMacroProject(path, plugin));
        return loader.Open(workspace, projectFilePath, _requestedTargetFramework, _requestedConfiguration);
    }

    public void SaveProject(Project project, string filePath)
    {
        ArgumentNullException.ThrowIfNull(project);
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

    private string BuildRavenCompilerPluginProject(
        string projectFilePath,
        MsBuildProjectEvaluationResult requestingProject,
        RavenWorkspace workspace)
    {
        var macroEvaluation = _evaluationCache.Evaluate(
            projectFilePath,
            requestingProject.TargetFramework,
            requestingProject.Configuration);
        var effectiveTargetFramework = macroEvaluation.TargetFramework ?? requestingProject.TargetFramework ?? workspace.DefaultTargetFramework;
        var outputPath = GetCompilerPluginOutputPath(projectFilePath, macroEvaluation.Configuration, effectiveTargetFramework, macroEvaluation.AssemblyName);
        var rebuildInputs = GetCompilerPluginRebuildInputs(macroEvaluation).ToArray();

        if (NeedsRebuild(projectFilePath, outputPath, rebuildInputs))
        {
            Directory.CreateDirectory(Path.GetDirectoryName(outputPath)!);

            var macroProjectSystem = new MsBuildProjectSystemService(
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
                targetFramework: requestingProject.TargetFramework ?? workspace.DefaultTargetFramework,
                projectSystemService: macroProjectSystem);

            var macroProjectId = macroWorkspace.OpenProject(projectFilePath);
            var macroProject = macroWorkspace.CurrentSolution.GetProject(macroProjectId)!;
            var loadableMacroReferences = ProjectContainsMacroApplications(macroProject)
                ? macroProject.MacroReferences.Where(IsLoadableMacroReference).ToArray()
                : [];
            if (loadableMacroReferences.Length != macroProject.MacroReferences.Count)
            {
                var retainedDisplays = loadableMacroReferences
                    .Select(static reference => reference.Display)
                    .Where(Path.IsPathFullyQualified)
                    .Select(Path.GetFullPath)
                    .ToHashSet(StringComparer.OrdinalIgnoreCase);
                var excludedDisplays = macroProject.MacroReferences
                    .Select(static reference => reference.Display)
                    .Where(Path.IsPathFullyQualified)
                    .Select(Path.GetFullPath)
                    .Where(path => !retainedDisplays.Contains(path))
                    .ToHashSet(StringComparer.OrdinalIgnoreCase);
                var metadataReferences = macroProject.MetadataReferences
                    .Where(reference => reference is not PortableExecutableReference portable ||
                        portable.FilePath is null ||
                        !excludedDisplays.Contains(Path.GetFullPath(portable.FilePath)))
                    .ToArray();
                var updatedSolution = macroWorkspace.CurrentSolution
                    .WithMacroReferences(macroProjectId, loadableMacroReferences)
                    .WithMetadataReferences(macroProjectId, metadataReferences);
                macroWorkspace.TryApplyChanges(
                    updatedSolution);
            }
            var macroCompilation = macroWorkspace.GetCompilation(macroProjectId);
            var pdbPath = Path.ChangeExtension(outputPath, ".pdb");
            var tempPePath = outputPath + ".tmp";
            var tempPdbPath = pdbPath + ".tmp";

            TryDeleteFile(tempPePath);
            TryDeleteFile(tempPdbPath);

            EmitResult emitResult;
            using (var peStream = File.Create(tempPePath))
            using (var pdbStream = File.Create(tempPdbPath))
            {
                emitResult = macroCompilation.Emit(peStream, pdbStream);
            }

            if (!emitResult.Success)
            {
                TryDeleteFile(tempPePath);
                TryDeleteFile(tempPdbPath);
                var diagnosticText = string.Join(Environment.NewLine, emitResult.Diagnostics.Select(static diagnostic => diagnostic.ToString()));
                throw new InvalidOperationException($"Failed to build macro project '{projectFilePath}'.{Environment.NewLine}{diagnosticText}");
            }

            ReplaceFile(tempPePath, outputPath);
            ReplaceFile(tempPdbPath, pdbPath);
        }

        return outputPath;
    }

    private static bool IsLoadableMacroReference(MacroReference reference)
    {
        try
        {
            _ = reference.Macros;
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static bool ProjectContainsMacroApplications(Project project)
    {
        foreach (var document in project.Documents)
        {
            var tree = document.GetSyntaxTreeAsync().GetAwaiter().GetResult();
            if (tree?.GetRoot().DescendantNodes().Any(static node =>
                    node is FreestandingMacroExpressionSyntax or FreestandingMacroMemberDeclarationSyntax or FreestandingMacroDeclarationSyntax ||
                    node is AttributeListSyntax { HashToken.Kind: not SyntaxKind.None }) == true)
            {
                return true;
            }
        }

        return false;
    }

    private static string BuildManagedMacroProject(
        string projectFilePath,
        MsBuildProjectEvaluationResult evaluation)
    {
        var startInfo = new ProcessStartInfo
        {
            FileName = "dotnet",
            RedirectStandardError = true,
            RedirectStandardOutput = true,
            UseShellExecute = false,
            WorkingDirectory = Path.GetDirectoryName(projectFilePath) ?? Environment.CurrentDirectory
        };
        startInfo.ArgumentList.Add("build");
        startInfo.ArgumentList.Add(projectFilePath);
        startInfo.ArgumentList.Add("--configuration");
        startInfo.ArgumentList.Add(evaluation.Configuration);
        if (!string.IsNullOrWhiteSpace(evaluation.TargetFramework))
        {
            startInfo.ArgumentList.Add("--framework");
            startInfo.ArgumentList.Add(evaluation.TargetFramework);
        }
        startInfo.ArgumentList.Add("--nologo");
        startInfo.ArgumentList.Add("--verbosity");
        startInfo.ArgumentList.Add("quiet");
        startInfo.ArgumentList.Add("/property:WarningLevel=0");

        using var process = Process.Start(startInfo)
            ?? throw new InvalidOperationException($"Failed to start a build for compiler-plugin project '{projectFilePath}'.");
        var standardOutput = process.StandardOutput.ReadToEndAsync();
        var standardError = process.StandardError.ReadToEndAsync();
        process.WaitForExit();
        var output = standardOutput.GetAwaiter().GetResult();
        var error = standardError.GetAwaiter().GetResult();

        if (process.ExitCode != 0)
        {
            var buildOutput = string.Join(
                Environment.NewLine,
                new[] { output, error }.Where(static text => !string.IsNullOrWhiteSpace(text)));
            throw new InvalidOperationException(
                $"Failed to build compiler-plugin project '{projectFilePath}'.{Environment.NewLine}{buildOutput}");
        }

        var outputPath = MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(
            projectFilePath,
            evaluation.Configuration,
            evaluation.TargetFramework);
        if (string.IsNullOrWhiteSpace(outputPath) || !File.Exists(outputPath))
        {
            throw new FileNotFoundException(
                $"Could not resolve compiler-plugin assembly output for project '{projectFilePath}'.",
                projectFilePath);
        }

        return outputPath;
    }

    internal static string GetCompilerPluginOutputPath(
        string projectFilePath,
        string configuration,
        string? targetFramework,
        string assemblyName)
    {
        var resolvedOutputPath = MsBuildProjectOutputResolver.ResolveProjectOutputPath(
            projectFilePath,
            targetFramework,
            RavenProjectConventions.Default,
            configuration);

        return resolvedOutputPath;
    }

    internal static IEnumerable<string> GetCompilerPluginRebuildInputs(MsBuildProjectEvaluationResult evaluation)
        => MsBuildMetadataProjectGraph.GetCompilerPluginRebuildInputs(evaluation);

    internal static bool NeedsRebuild(string projectFilePath, string outputPath, IEnumerable<string?> sourcePaths)
    {
        if (!File.Exists(outputPath))
            return true;

        var outputInfo = new FileInfo(outputPath);
        if (!outputInfo.Exists || outputInfo.Length == 0)
            return true;

        var outputWriteTime = outputInfo.LastWriteTimeUtc;
        if (File.GetLastWriteTimeUtc(projectFilePath) > outputWriteTime)
            return true;

        foreach (var sourcePath in sourcePaths)
        {
            if (string.IsNullOrWhiteSpace(sourcePath) || !File.Exists(sourcePath))
                continue;

            if (File.GetLastWriteTimeUtc(sourcePath) > outputWriteTime)
                return true;
        }

        return false;
    }

    private static void ReplaceFile(string sourcePath, string destinationPath)
    {
        if (File.Exists(destinationPath))
            File.Delete(destinationPath);

        File.Move(sourcePath, destinationPath);
    }

    private static void TryDeleteFile(string path)
    {
        if (File.Exists(path))
            File.Delete(path);
    }
}
