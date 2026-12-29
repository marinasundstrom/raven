using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class MsBuildMetadataProjectGraphTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory();
    private readonly Provider _provider = new();
    private readonly ProjectSystemPerformanceInstrumentation _metrics = new();

    [Trait("Target", "DotNet")]
    [Fact]
    public void BuildOrderVisitsSharedDependenciesOnceWithoutReadingOutputs()
    {
        var common = WriteProject("Common");
        var left = WriteProject("Left", Reference("Common"));
        var right = WriteProject("Right", Reference("Common"));
        var app = WriteProject("App", Reference("Left") + Reference("Right"), output: "Exe");
        Assert.Equal(new[] { common, left, right, app }, Graph().GetBuildOrder(app));
        Assert.Empty(_provider.Outputs);
        Assert.Empty(_provider.Validated);
        Assert.Equal(4, _metrics.CaptureSnapshot().EvaluationRequests);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void InputPathsReadEachProjectOnceAndRefreshBetweenRequests()
    {
        var props = FileInRoot("Options.props");
        File.WriteAllText(props, "<Project />");
        var library = WriteProject("Library", Metadata("core.bin"), import: "<Import Project=\"Options.props\" />");
        var app = WriteProject("App", Reference("Library") + Metadata("core.bin"));
        var graph = Graph();
        var paths = graph.GetInputPaths(app);
        Assert.Contains(props, paths);
        Assert.Contains(library, paths);
        Assert.Contains(app, paths);
        Assert.Contains(FileInRoot("Library.bin"), paths);
        Assert.Contains(FileInRoot("Library.xml"), paths);
        Assert.Contains(FileInRoot("Library.docs"), paths);
        Assert.Contains(FileInRoot("App.config"), paths);
        Assert.Equal(1, paths.Count(path => path == FileInRoot("core.bin")));
        Assert.Equal(new[] { library, app }, _provider.Inputs);
        Assert.Empty(_provider.Validated);
        Assert.Equal(2, _metrics.CaptureSnapshot().EvaluationRequests);

        WriteProject("App", Metadata("updated.bin"));
        var updated = graph.GetInputPaths(app);
        Assert.Contains(FileInRoot("updated.bin"), updated);
        Assert.DoesNotContain(library, updated);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ReferencesValidateDependenciesAndExcludeRootOutput()
    {
        WriteProject("Library", Metadata("core.bin"));
        var app = WriteProject("App", Reference("Library") + Metadata("core.bin"));
        var graph = Graph();
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = MsBuildProjectEvaluator.Evaluate(app, RavenProjectConventions.Default, "net11.0", "Debug");
        Assert.Equal(new[] { FileInRoot("core.bin"), FileInRoot("Library.bin") }, graph.GetReferences(app, root));
        Assert.Equal(new[] { "Library" }, _provider.Validated);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void PluginInputsAreWatchedButExcludedFromBuildOrder()
    {
        var source = FileInRoot("Plugin.cs");
        File.WriteAllText(source, "[assembly: Raven.CodeAnalysis.Macros.RavenCompilerPluginAttribute(typeof(Plugin))]");
        var plugin = WriteProject("Plugin", "<Compile Include=\"Plugin.cs\" />", format: "CLI");
        var app = WriteProject("App", Reference("Plugin"));
        var graph = Graph();
        Assert.Equal(app, Assert.Single(graph.GetBuildOrder(app)));
        var inputs = graph.GetInputPaths(app);
        Assert.Contains(source, inputs);
        Assert.Contains(plugin, inputs);
        Assert.Empty(_provider.Outputs);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void MissingProjectReportsTheReferencedPath()
    {
        var app = WriteProject("App", Reference("Missing"));
        var error = Assert.Throws<FileNotFoundException>(() => Graph().GetBuildOrder(app));
        Assert.Equal(FileInRoot("Missing.rvnproj"), error.FileName);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void CycleReportsTheActiveProject()
    {
        var app = WriteProject("App", Reference("Library"));
        WriteProject("Library", Reference("App"));
        var error = Assert.Throws<InvalidOperationException>(() => Graph().GetBuildOrder(app));
        Assert.Contains(app, error.Message);
    }

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData("CLI", "Library", "")]
    [InlineData("Test", "Exe", "")]
    [InlineData("Test", "Library", "<PackageReference Include=\"Example\" Version=\"1.0.0\" />")]
    [InlineData("Test", "Library", "<FrameworkReference Include=\"Example\" />")]
    public void RejectsUnsupportedDependencies(string format, string output, string items)
    {
        var dependency = WriteProject("Library", items, format, output);
        var app = WriteProject("App", Reference("Library"));
        var error = Assert.Throws<NotSupportedException>(() => Graph().GetBuildOrder(app));
        Assert.Contains(dependency, error.Message);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void RejectsRepeatedMetadataWithinOneProject()
    {
        var app = WriteProject("App", Metadata("core.bin") + Metadata("core.bin"));
        Assert.Throws<InvalidDataException>(() => Graph().GetInputPaths(app));
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void OrdinaryProjectOnlyWatchesExistingReferencesAndProviderInputs()
    {
        var reference = FileInRoot("core.dll");
        File.WriteAllText(reference, "");
        var app = WriteProject("App", Metadata("core.dll"), format: "CLI");
        Assert.Equal(new[] { reference, FileInRoot("core.xml"), FileInRoot("core.docs"), FileInRoot("App.config") },
            Graph().GetInputPaths(app));
    }

    [Trait("Target", "NeoCLR")]
    [Fact]
    public void NeoCLRGraphRejectsDotNetDependencyWithMatchingFormat()
    {
        var lib = WriteProject("Library");
        var app = WriteProject("App", Reference("Library"), platform: "NeoCLR");
        var graph = Graph();
        Assert.Contains(lib, Assert.Throws<NotSupportedException>(() => graph.GetBuildOrder(app)).Message);

        WriteProject("Library", platform: "NeoCLR");
        Assert.Equal(new[] { lib, app }, graph.GetBuildOrder(app));
    }

    private MsBuildMetadataProjectGraph Graph() =>
        new(new MsBuildProjectEvaluationCache(RavenProjectConventions.Default, _metrics), _provider, "net11.0", "Debug");

    private string FileInRoot(string name) => Path.Combine(_root.FullName, name);

    private static string Reference(string name) => $"<ProjectReference Include=\"{name}.rvnproj\" />";
    private static string Metadata(string name) => $"<Reference Include=\"{name}\"><HintPath>{name}</HintPath></Reference>";

    private string WriteProject(string name, string items = "", string format = "Test", string output = "Library", string import = "", string platform = "DotNet")
    {
        var path = FileInRoot(name + ".rvnproj");
        File.WriteAllText(path, $"""
            <Project>
              {import}
              <PropertyGroup>
                <RavenTargetPlatform>{platform}</RavenTargetPlatform>
                <RavenMetadataFormat>{format}</RavenMetadataFormat>
                <OutputType>{output}</OutputType>
              </PropertyGroup>
              <ItemGroup>{items}</ItemGroup>
            </Project>
            """);
        return path;
    }

    public void Dispose() => _root.Delete(recursive: true);

    private sealed class Provider : IProjectMetadataProvider
    {
        public string MetadataFormat => "Test";
        public List<string> Inputs { get; } = [];
        public List<string> Outputs { get; } = [];
        public List<string> Validated { get; } = [];

        public IReadOnlyList<string> GetInputPaths(string path, IReadOnlyDictionary<string, string> properties)
        {
            Inputs.Add(path);
            return [Path.ChangeExtension(path, ".config")];
        }

        public string GetOutputPath(string path, string assemblyName)
        {
            Outputs.Add(path);
            return Path.ChangeExtension(path, ".bin");
        }

        public void ValidateProjectArtifact(string path, string assemblyName) => Validated.Add(assemblyName);

        public ProjectMetadataConfiguration Load(string path, string assemblyName, CompilationOptions options,
            IReadOnlyDictionary<string, string> properties, IReadOnlyList<string> references) =>
            throw new InvalidOperationException("Graph inspection must not load artifacts.");
    }
}
