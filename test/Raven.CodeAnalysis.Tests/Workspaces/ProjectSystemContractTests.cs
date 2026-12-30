using System.Diagnostics;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ProjectSystemContractTests
{
    private sealed class Provider : IProjectMetadataProvider
    {
        public string MetadataFormat => "Test";

        public ProjectMetadataConfiguration Load(string projectFilePath, string assemblyName,
            CompilationOptions options, IReadOnlyDictionary<string, string> properties, IReadOnlyList<string> referencePaths) =>
            new(options, [.. referencePaths.Select(MetadataReference.CreateFromFile)]);
    }

    private sealed class ArtifactProvider : IProjectMetadataProvider
    {
        public string MetadataFormat => "Custom";
        public string GetOutputPath(string projectFilePath, string assemblyName) => assemblyName + ".custom";

        public void ValidateProjectArtifact(string path, string assemblyName)
        {
            if (path != assemblyName + ".custom")
                throw new InvalidDataException();
        }

        public IReadOnlyList<string> GetInputPaths(string projectFilePath, IReadOnlyDictionary<string, string> properties) =>
            [properties["Core"]];

        public ProjectMetadataConfiguration Load(string projectFilePath, string assemblyName,
            CompilationOptions options, IReadOnlyDictionary<string, string> properties, IReadOnlyList<string> referencePaths) =>
            new(options, []);
    }

    [Fact]
    public void DefaultProviderRequiresExplicitProjectReferenceSupport()
    {
        IProjectMetadataProvider provider = new Provider();
        Assert.Empty(provider.GetInputPaths("app.rvnproj", new Dictionary<string, string>()));
        Assert.Throws<NotSupportedException>(() => provider.GetOutputPath("app.rvnproj", "App"));
        provider.ValidateProjectArtifact("artifact", "App");
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var config = provider.Load("app.rvnproj", "App", options, new Dictionary<string, string>(), [typeof(object).Assembly.Location]);
        Assert.Same(options, config.Options);
        Assert.Single(config.References);
        Assert.Equal(config, config with { Options = options });
    }

    [Fact]
    public void OverridesSelectAndValidateTargetArtifacts()
    {
        IProjectMetadataProvider provider = new ArtifactProvider();
        var paths = provider.GetInputPaths("app.rvnproj", new Dictionary<string, string> { ["Core"] = "core.custom" });
        Assert.Equal("core.custom", Assert.Single(paths));
        Assert.Equal("App.custom", provider.GetOutputPath("app.rvnproj", "App"));
        provider.ValidateProjectArtifact("App.custom", "App");
        Assert.Throws<InvalidDataException>(() => provider.ValidateProjectArtifact("App.dll", "App"));
    }

    [Fact]
    public void ReferencesKeepTheirValueSemantics()
    {
        Assert.Equal(ProjectReferenceLoadMode.Source, default);
        Assert.NotEqual(ProjectReferenceLoadMode.Source, ProjectReferenceLoadMode.Metadata);
        var package = new PackageReferenceInfo("library", "1.0");
        Assert.Equal(package, new PackageReferenceInfo("library", "1.0"));
        Assert.NotEqual(package, package with { Version = "2.0" });
        Assert.Equal(new FrameworkReferenceInfo("platform"), new FrameworkReferenceInfo("platform"));
    }

    [Fact]
    public void ConcurrentEvaluationCountsAreReportedInStopwatchUnits()
    {
        var counters = new ProjectSystemPerformanceInstrumentation();
        var empty = counters.CaptureSnapshot();
        Parallel.For(0, 100, i =>
        {
            counters.RecordEvaluationRequest();
            if (i % 2 == 0)
                counters.RecordEvaluationCacheHit();
            else
                counters.RecordEvaluation(Stopwatch.Frequency);
        });
        counters.RecordEvaluationCacheInvalidation();
        counters.RecordEvaluationFailure();
        Assert.Equal(default, empty);
        Assert.Equal(new ProjectSystemPerformanceSnapshot(100, 50, 50, 1, 1, TimeSpan.FromSeconds(50)),
            counters.CaptureSnapshot());
    }
}
