using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class MsBuildProjectLoaderTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory();
    private readonly AdhocWorkspace _workspace = new();
    private readonly ProjectSystemPerformanceInstrumentation _metrics = new();
    private readonly List<string> _plugins = [];

    [Trait("Target", "DotNet")]
    [Fact]
    public void SourceDiamondLoadsOnceAndReusesOpenedRoot()
    {
        var common = WriteProject("Common", "<Compile Include=\"Common.rvn\" />");
        File.WriteAllText(FileInRoot("Common.rvn"), "class Common {}");
        WriteProject("Left", Reference("Common"));
        WriteProject("Right", Reference("Common"));
        var app = WriteProject("App", Reference("Left") + Reference("Right"));
        var loader = Loader();
        var id = loader.Open(_workspace, Path.GetRelativePath(Environment.CurrentDirectory, app), null, null);
        var solution = _workspace.CurrentSolution;
        Assert.Equal(4, solution.Projects.Count());
        Assert.Equal(4, _metrics.CaptureSnapshot().EvaluationRequests);
        var project = solution.GetProject(id)!;
        Assert.Equal(app, project.FilePath);
        Assert.Equal(2, project.ProjectReferences.Count);
        var dependency = solution.Projects.Single(p => p.FilePath == common);
        Assert.Contains(dependency.Documents, d => d.Name == "Common.rvn" && d.Text.ToString() == "class Common {}");
        foreach (var reference in project.ProjectReferences)
            Assert.Equal(dependency.Id, Assert.Single(solution.GetProject(reference.ProjectId)!.ProjectReferences).ProjectId);
        Assert.Equal(id, loader.Open(_workspace, app, null, null));
        Assert.Same(solution, _workspace.CurrentSolution);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void CycleLeavesWorkspaceUnchangedAndCanBeRepaired()
    {
        var app = WriteProject("App", Reference("Library"));
        WriteProject("Library", Reference("App"));
        var initial = _workspace.CurrentSolution;
        var loader = Loader();
        var error = Assert.Throws<InvalidOperationException>(() => loader.Open(_workspace, app, null, null));
        Assert.Contains(app, error.Message);
        Assert.Same(initial, _workspace.CurrentSolution);

        WriteProject("Library");
        loader.Open(_workspace, app, null, null);
        Assert.Equal(2, _workspace.CurrentSolution.Projects.Count());
        Assert.Equal(4, _metrics.CaptureSnapshot().Evaluations);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void MetadataModeRequiresBuiltOutputAndDoesNotImportSource()
    {
        var app = WriteProject("App", Reference("Library"));
        WriteProject("Library", properties: "<TargetPath>built.dll</TargetPath>");
        var loader = Loader(ProjectReferenceLoadMode.Metadata);
        var output = FileInRoot("built.dll");
        Assert.Equal(output, Assert.Throws<FileNotFoundException>(() => loader.Open(_workspace, app, null, null)).FileName);
        Assert.Empty(_workspace.CurrentSolution.Projects);
        File.Copy(typeof(object).Assembly.Location, output);
        loader.Open(_workspace, app, null, null);
        var project = Assert.Single(_workspace.CurrentSolution.Projects);
        Assert.Empty(project.ProjectReferences);
        Assert.Equal(output, Assert.Single(project.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void HostReferencesPrecedeExplicitReferencesAndSupportExcludesSelfAndDuplicates()
    {
        var app = WriteProject("App", "<Reference Include=\"Other\"><HintPath>Other.dll</HintPath></Reference>");
        var other = FileInRoot("Other.dll");
        var support = FileInRoot("Support.dll");
        File.WriteAllText(other, "");
        var host = typeof(object).Assembly.Location;
        Loader(host: true, support: [FileInRoot("App.dll"), other, support, support]).Open(_workspace, app, null, null);
        var project = Assert.Single(_workspace.CurrentSolution.Projects);
        Assert.Equal(new[] { host, other, support }, project.MetadataReferences.OfType<PortableExecutableReference>().Select(r => r.FilePath));
    }

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CompilerPluginAddsMacroAndMetadataInsteadOfSource(bool alreadyOpen)
    {
        var app = WriteProject("App", Reference("Plugin"));
        var plugin = WriteProject("Plugin", "<Compile Include=\"Plugin.cs\" />");
        File.WriteAllText(FileInRoot("Plugin.cs"), "[assembly: Raven.CodeAnalysis.Macros.RavenCompilerPluginAttribute(typeof(Plugin))]");
        var loader = Loader();
        if (alreadyOpen)
            loader.Open(_workspace, plugin, null, null);

        var id = loader.Open(_workspace, app, null, null);
        var project = _workspace.CurrentSolution.GetProject(id)!;
        Assert.Empty(project.ProjectReferences);
        Assert.Equal(plugin, Assert.Single(_plugins));
        Assert.Equal(plugin, Assert.Single(project.MacroReferences).SourceProjectFilePath);
        Assert.Single(project.MetadataReferences);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ExplicitCoreExcludesFrameworkAndSupportAssemblies()
    {
        var path = WriteProject("App", properties: "<RavenMetadataCoreAssemblyName>Custom.Core</RavenMetadataCoreAssemblyName>");
        Loader(host: true, support: [FileInRoot("Support.dll")]).Open(_workspace, path, null, null);
        Assert.Empty(Assert.Single(_workspace.CurrentSolution.Projects).MetadataReferences);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ManagedReferenceUsesProjectRelativeOutput()
    {
        var app = WriteProject("App", "<ProjectReference Include=\"Managed.csproj\" />");
        File.WriteAllText(FileInRoot("Managed.csproj"), """
            <Project><PropertyGroup><TargetPath>Managed.dll</TargetPath></PropertyGroup></Project>
            """);
        var output = FileInRoot("Managed.dll");
        File.Copy(typeof(object).Assembly.Location, output);
        Loader().Open(_workspace, app, null, null);
        var project = Assert.Single(_workspace.CurrentSolution.Projects);
        Assert.Equal(output, Assert.Single(project.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
    }

    [Trait("Target", "NeoCLR")]
    [Fact]
    public void NeoCLRExplicitProviderExcludesHostSupportAndDependencySources()
    {
        const string properties = "<RavenTargetPlatform>NeoCLR</RavenTargetPlatform><RavenMetadataFormat>Test</RavenMetadataFormat>";
        var app = WriteProject("App", Reference("Library"), properties);
        WriteProject("Library", properties: properties);
        Assert.Throws<NotSupportedException>(() => Loader().Open(_workspace, app, null, null));
        var provider = new Provider();
        Loader(host: true, support: [FileInRoot("Support.dll")], provider: provider).Open(_workspace, app, null, null);
        var project = Assert.Single(_workspace.CurrentSolution.Projects);
        Assert.Equal(TargetPlatform.NeoCLR, project.CompilationOptions!.TargetPlatform);
        Assert.Equal(FileInRoot("Library.bin"), Assert.Single(project.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
        Assert.Equal("Library", Assert.Single(provider.Validated));
    }

    private MsBuildProjectLoader Loader(ProjectReferenceLoadMode mode = ProjectReferenceLoadMode.Source,
        bool host = false, string[]? support = null, IProjectMetadataProvider? provider = null)
    {
        var cache = new MsBuildProjectEvaluationCache(RavenProjectConventions.Default, _metrics);
        return new MsBuildProjectLoader(RavenProjectConventions.Default, cache, new(cache, provider, null, null),
            provider, true, false, host, support ?? [], mode, "net11.0",
            _ => [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            (path, owner, plugin) =>
            {
                _plugins.Add(path);
                return typeof(object).Assembly.Location;
            });
    }

    private sealed class Provider : IProjectMetadataProvider
    {
        public string MetadataFormat => "Test";
        public List<string> Validated { get; } = [];
        public string GetOutputPath(string path, string name) => Path.ChangeExtension(path, ".bin");
        public void ValidateProjectArtifact(string path, string name) => Validated.Add(name);
        public ProjectMetadataConfiguration Load(string path, string name, CompilationOptions options,
            IReadOnlyDictionary<string, string> properties, IReadOnlyList<string> references) =>
            new(options, [.. references.Select(MetadataReference.CreateFromFile)]);
    }

    private string FileInRoot(string name) => Path.Combine(_root.FullName, name);

    private static string Reference(string name) => $"<ProjectReference Include=\"{name}.rvnproj\" />";

    private string WriteProject(string name, string items = "", string properties = "")
    {
        var path = FileInRoot(name + ".rvnproj");
        File.WriteAllText(path, $"""
            <Project>
              <PropertyGroup>
                <TargetFramework>net11.0</TargetFramework>
                <OutputType>Library</OutputType>
                {properties}
              </PropertyGroup>
              <ItemGroup>{items}</ItemGroup>
            </Project>
            """);
        return path;
    }

    public void Dispose() => _root.Delete(recursive: true);
}
