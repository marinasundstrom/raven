using System.Reflection;
using System.Runtime.Loader;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "DotNet")]
public sealed class EmbeddedResourceProjectTests : IDisposable
{
    private readonly string _root = Path.Combine(Path.GetTempPath(), "raven-resources-" + Guid.NewGuid().ToString("N"));

    public EmbeddedResourceProjectTests() => Directory.CreateDirectory(_root);

    [Fact]
    public void EvaluatedItemsPreserveNamesVisibilityAndSnapshotIdentity()
    {
        File.WriteAllText(Path.Combine(_root, "Resources.props"), """
            <Project><ItemGroup>
              <EmbeddedResource Include="data.bin" LogicalName="Exact.Name" Access="Private" />
              <EmbeddedResource Include="linked.bin" Link="Data/linked.bin" />
              <EmbeddedResource Include="named.bin" ManifestResourceName="Manifest.Name" />
              <EmbeddedResource Include="absent.bin" Condition="'$(Configuration)' == 'Never'" />
            </ItemGroup></Project>
            """);
        var path = WriteProject("""
            <PropertyGroup><RootNamespace>Catalog</RootNamespace></PropertyGroup>
            <Import Project="Resources.props" />
            """);
        var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
            RavenProjectConventions.Default, resolvePackageReferences: false));
        var id = workspace.OpenProject(path);
        var project = workspace.CurrentSolution.GetProject(id)!;
        Assert.Equal(new[] { "Exact.Name", "Catalog.Data.linked.bin", "Manifest.Name" },
            project.EmbeddedResources.Select(r => r.ResourceName));
        Assert.False(project.EmbeddedResources[0].IsPublic);
        Assert.True(project.EmbeddedResources[1].IsPublic);
        Assert.Equal(Path.Combine(_root, "data.bin"), project.EmbeddedResources[0].FilePath);
        var changed = project.Solution.WithParseOptions(id, new ParseOptions())
            .WithCompilerGeneratedFilesOutputPath(id, "generated")
            .WithTargetFramework(id, "net11.0")
            .WithCompilationOptions(id, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)).GetProject(id)!;
        Assert.Equal(project.EmbeddedResources, changed.EmbeddedResources);
        Assert.Equal("generated", changed.CompilerGeneratedFilesOutputPath);
        var empty = changed.WithEmbeddedResources([]);
        Assert.Empty(empty.EmbeddedResources);
        Assert.Equal(3, project.EmbeddedResources.Count);
        workspace.SaveProject(id, path);
        var evaluation = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default);
        Assert.Equal(project.EmbeddedResources, evaluation.EmbeddedResources);
        Assert.Contains(Path.Combine(_root, "data.bin"), evaluation.EvaluationInputPaths);
    }

    [Theory]
    [InlineData("<EmbeddedResource Include='data.bin' Access='Hidden' />", "Invalid embedded resource access")]
    [InlineData("<EmbeddedResource Include='a.bin' LogicalName='Same'/><EmbeddedResource Include='b.bin' LogicalName='Same'/>", "Duplicate embedded resource name")]
    [InlineData("<EmbeddedResource Include='data.resx'/>", ".resx")]
    public void InvalidResourceConfigurationIsReported(string items, string expected)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var path = WriteProject("<ItemGroup>" + items + "</ItemGroup>");
        var error = Assert.Throws<InvalidDataException>(() => MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default));
        Assert.Contains(expected, error.Message);
    }

    [Fact]
    public void ProjectResourcesReachReflectionAndReadFreshContentsPerEmit()
    {
        File.WriteAllText(Path.Combine(_root, "data.bin"), "first");
        var path = WriteProject("<ItemGroup><EmbeddedResource Include='data.bin' LogicalName='Catalog.Data' Access='Private'/></ItemGroup>");
        var workspace = RavenWorkspace.Create(targetFramework: TestMetadataReferences.TargetFramework,
            projectSystemService: new MsBuildProjectSystemService(RavenProjectConventions.Default, resolvePackageReferences: false));
        var id = workspace.OpenProject(path);
        var project = workspace.CurrentSolution.GetProject(id)!;
        var options = new EmitOptions().WithManifestResources(project.EmbeddedResources.Select(r => r.ToResourceDescription()));
        var compilation = workspace.GetCompilation(id);
        foreach (var content in new[] { "first", "second" })
        {
            File.WriteAllText(Path.Combine(_root, "data.bin"), content);
            using var image = new MemoryStream();
            var result = compilation.Emit(image, null, options);
            Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            var context = new AssemblyLoadContext(Guid.NewGuid().ToString(), isCollectible: true);
            try
            {
                image.Position = 0;
                var assembly = context.LoadFromStream(image);
                Assert.Equal(new[] { "Catalog.Data" }, assembly.GetManifestResourceNames());
                using var reader = new StreamReader(assembly.GetManifestResourceStream("Catalog.Data")!);
                Assert.Equal(content, reader.ReadToEnd());
            }
            finally { context.Unload(); }
        }
    }

    private string WriteProject(string body)
    {
        var path = Path.Combine(_root, "App.rvnproj");
        File.WriteAllText(path, "<Project><PropertyGroup><OutputType>Library</OutputType><RavenGenerateDocumentation>false</RavenGenerateDocumentation></PropertyGroup>" + body + "</Project>");
        return path;
    }

    public void Dispose() => Directory.Delete(_root, recursive: true);
}
