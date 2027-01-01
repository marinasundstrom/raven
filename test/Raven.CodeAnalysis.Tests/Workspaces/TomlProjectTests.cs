namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class TomlProjectTests : IDisposable
{
    private readonly DirectoryInfo directory = Directory.CreateTempSubdirectory();

    [Fact, Trait("Target", "DotNet")]
    public void DefaultWorkspaceOpensTomlAsDotNetAndPreservesPackageDeclarationsAcrossEdits()
    {
        var path = Path.Combine(directory.FullName, "raven.toml");
        File.WriteAllText(path, """
            [project]
            name = 'Shipping'
            type = 'library'
            version = '0.1.0'
            [build]
            optimize = true
            """);
        File.WriteAllText(Path.Combine(directory.FullName, "Types.rvn"), "class Shipment {}");
        File.WriteAllText(Path.Combine(directory.CreateSubdirectory("obj").FullName, "Excluded.rvn"), "invalid");
        var workspace = RavenWorkspace.Create();
        Assert.True(workspace.Services.ProjectSystemService!.CanOpenProject(path));
        var id = workspace.OpenProject(path);
        var project = workspace.CurrentSolution.GetProject(id)!;
        Assert.Equal(id, workspace.OpenProject(path));
        Assert.Equal("Shipping", project.AssemblyName);
        Assert.Equal("0.1.0", project.PackageVersion);
        Assert.Equal(TargetPlatform.DotNet, project.CompilationOptions!.TargetPlatform);
        Assert.Equal(OptimizationLevel.Release, project.CompilationOptions.OptimizationLevel);
        Assert.Equal(OutputKind.DynamicallyLinkedLibrary, project.CompilationOptions.OutputKind);
        Assert.Equal("Types.rvn", Assert.Single(project.Documents).Name);
        Assert.NotEmpty(project.MetadataReferences);
        Assert.NotNull(workspace.GetCompilation(id).GetTypeByMetadataName("Shipment"));
        var edited = workspace.CurrentSolution.WithCompilationOptions(id, new CompilationOptions());
        Assert.Equal("0.1.0", edited.GetProject(id)!.PackageVersion);
    }

    [Fact, Trait("Target", "DotNet")]
    public void LinkedSourcesAndProjectReferencesAreRelativeToTheDeclaringManifest()
    {
        var app = directory.CreateSubdirectory("app").FullName;
        var lib = directory.CreateSubdirectory("lib").FullName;
        File.WriteAllText(Path.Combine(lib, "raven.toml"), "[project]\nname = 'Library'\ntype = 'library'");
        File.WriteAllText(Path.Combine(lib, "Cargo.rvn"), "public class Cargo {}");
        File.WriteAllText(Path.Combine(directory.FullName, "Linked.rvn"), "public class Linked {}");
        File.WriteAllText(Path.Combine(app, "Excluded.rvn"), "invalid");
        Directory.CreateDirectory(Path.Combine(app, "src"));
        File.WriteAllText(Path.Combine(app, "src", "Local.rvn"), "public class Local {}");
        var path = Path.Combine(app, "raven.toml");
        File.WriteAllText(path, """
            [project]
            name = 'Consumer'
            type = 'library'
            framework = 'net10.0'
            [build]
            sources = ['../Linked.rvn', 'src/*.rvn', 'src/Local.rvn']
            project-references = ['../lib/raven.toml']
            """);
        var workspace = RavenWorkspace.Create();
        var id = workspace.OpenProject(path);
        var project = workspace.CurrentSolution.GetProject(id)!;
        Assert.Equal("net10.0", project.TargetFramework);
        Assert.Equal(new[] { "Linked.rvn", "Local.rvn" }, project.Documents
            .Where(d => d.FilePath == Path.Combine(directory.FullName, "Linked.rvn") ||
                        d.FilePath?.StartsWith(app + Path.DirectorySeparatorChar) == true && !d.FilePath.Contains("obj"))
            .Select(d => d.Name).Order());
        Assert.Equal("Library", workspace.CurrentSolution.GetProject(Assert.Single(project.ProjectReferences).ProjectId)!.Name);
        Assert.NotNull(workspace.GetCompilation(id).GetTypeByMetadataName("Cargo"));
    }

    private sealed class RecordingProvider : IProjectMetadataProvider, IProjectSdkResolver
    {
        public string MetadataFormat => "NeoCLR";
        public IReadOnlyList<PackageReferenceInfo>? Dependencies { get; private set; }

        public ProjectSdkInputs ResolveSdk(string projectFilePath, IReadOnlyList<PackageReferenceInfo> dependencies)
        {
            Dependencies = dependencies;
            return new(System.Collections.Immutable.ImmutableDictionary<string, string>.Empty, [], [], [projectFilePath]);
        }

        public ProjectMetadataConfiguration Load(string projectFilePath, string assemblyName, CompilationOptions options,
            IReadOnlyDictionary<string, string> properties, IReadOnlyList<string> referencePaths) => new(options, []);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("raven.toml")]
    [InlineData("Shipping.rvnproj")]
    public void ShippingFormatsPassIdenticalDeclarationsToTargetResolver(string file)
    {
        var path = Path.Combine(directory.FullName, file);
        var fixture = Path.Combine(TestRepository.Root, "test", "fixtures", "project-system", "shipping");
        File.Copy(Path.Combine(fixture, file), path);
        File.Copy(Path.Combine(fixture, "Main.rvn"), Path.Combine(directory.FullName, "Main.rvn"));
        var provider = new RecordingProvider();
        var service = new RavenProjectSystemService(RavenProjectConventions.Default, true, null, null, metadataProvider: provider);
        var workspace = RavenWorkspace.Create(projectSystemService: service);
        var project = workspace.CurrentSolution;
        var id = workspace.OpenProject(path);
        var loaded = workspace.CurrentSolution.GetProject(id)!;
        Assert.Empty(project.Projects);
        Assert.Equal("Shipping", loaded.AssemblyName);
        Assert.Equal("0.1.0", loaded.PackageVersion);
        Assert.Equal(new PackageReferenceInfo("Neo.Web", "0.1.0-preview.25"), Assert.Single(provider.Dependencies!));
        Assert.Equal(provider.Dependencies, loaded.PackageReferences);
        Assert.Equal(TargetPlatform.NeoCLR, loaded.CompilationOptions!.TargetPlatform);
        Assert.Equal(OutputKind.ConsoleApplication, loaded.CompilationOptions.OutputKind);
        Assert.Equal(OptimizationLevel.Release, loaded.CompilationOptions.OptimizationLevel);
        Assert.False(loaded.ParseOptions!.EnableCharKeyword);
        Assert.Empty(loaded.MetadataReferences);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("[project]\nname = 'Shipping'\ntarget = 'unknown'")]
    [InlineData("[project]\nname = 'Shipping'\n[build]\noptimize = 'true'")]
    [InlineData("[project]\nname = 'Shipping'\n[dependencies]\nNeo.Web = '1'")]
    [InlineData("[project]\nname = 'Shipping'\nname = 'Other'")]
    public void InvalidManifestLeavesWorkspaceIntact(string manifest)
    {
        var path = Path.Combine(directory.FullName, "raven.toml");
        File.WriteAllText(path, manifest);
        var workspace = RavenWorkspace.Create();
        var before = workspace.CurrentSolution;
        Assert.Contains(path, Assert.Throws<InvalidDataException>(() => workspace.OpenProject(path)).Message);
        Assert.Same(before, workspace.CurrentSolution);
    }

    public void Dispose() => directory.Delete(true);
}
