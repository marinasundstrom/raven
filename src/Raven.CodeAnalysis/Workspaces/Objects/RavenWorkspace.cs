using System;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis;

/// <summary>
/// A workspace that resolves framework references when loading projects.
/// </summary>
public sealed class RavenWorkspace : Workspace
{
    private readonly string _sdkVersion;

    private RavenWorkspace(
        string sdkVersion,
        string defaultTargetFramework,
        IProjectSystemService? projectSystemService,
        IWorkspaceEventSink? workspaceEventSink)
        : base(
            "Raven",
            new HostServices(
                new SyntaxTreeProvider(),
                new PersistenceService(),
                projectSystemService ?? new MsBuildProjectSystemService(),
                workspaceEventSink))
    {
        _sdkVersion = sdkVersion;
        DefaultTargetFramework = defaultTargetFramework;
    }

    /// <summary>
    /// Creates a new <see cref="RavenWorkspace"/> for the
    /// specified SDK version and target framework. If either is <c>null</c>, the latest
    /// installed combination is used.
    /// </summary>
    public static RavenWorkspace Create(
        string? sdkVersion = null,
        string? targetFramework = null,
        IProjectSystemService? projectSystemService = null,
        IWorkspaceEventSink? workspaceEventSink = null)
    {
        var pattern = sdkVersion;
        if (!string.IsNullOrWhiteSpace(pattern) && pattern.IndexOf('*') < 0 && pattern.IndexOf('?') < 0)
            pattern += "*";

        var version = TargetFrameworkResolver.ResolveLatestInstalledVersion(pattern, targetFramework);
        var tfm = version.Moniker.ToTfm();
        return new RavenWorkspace(pattern ?? "*", tfm, projectSystemService, workspaceEventSink);
    }

    internal string DefaultTargetFramework { get; }

    internal MetadataReference[] GetFrameworkReferences(string targetFramework)
    {
        var version = TargetFrameworkResolver.ResolveVersion(targetFramework);
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(version, _sdkVersion);
        if (paths.Length == 0)
        {
            return new[] { MetadataReference.CreateFromFile(typeof(object).Assembly.Location) };
        }

        return paths
            .Where(p => File.Exists(p))
            .Select(MetadataReference.CreateFromFile)
            .ToArray();
    }

    /// <summary>
    /// Adds a new project to the workspace.
    /// </summary>
    public ProjectId AddProject(
        string name,
        string? filePath = null,
        string? assemblyName = null,
        CompilationOptions? compilationOptions = null,
        string? targetFramework = null,
        ProjectDocumentationOptions? documentationOptions = null,
        ParseOptions? parseOptions = null)
    {
        var options = compilationOptions ?? new CompilationOptions(OutputKind.ConsoleApplication);

        var solution = CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, name, filePath, assemblyName, options, documentationOptions, parseOptions);
        solution = solution.WithTargetFramework(projectId, targetFramework);
        TryApplyChanges(solution);
        return projectId;
    }

}
