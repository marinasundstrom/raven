using System;
using System.IO;
using System.Linq;
using System.Threading.Tasks;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed partial class MsBuildProjectSystemServiceTests
{
    [Fact]
    public void Cache_ParallelReadersShareEvaluationAndSeparateConfigurations()
    {
        WithCache((path, cache, counters) =>
        {
            Parallel.For(0, 8, i =>
            {
                var result = cache.Evaluate(path, i % 2 == 0 ? "net11.0" : "NET11.0", "Debug");
                Assert.Equal("Debug", result.Configuration);
            });
            Assert.Equal(7, counters.CaptureSnapshot().EvaluationCacheHits);
            Assert.Equal("Release", cache.Evaluate(path, "net11.0", "Release").Configuration);
            cache.Evaluate(path, "net10.0", "Release");
            Assert.Equal(3, counters.CaptureSnapshot().Evaluations);
        });
    }

    [Fact]
    public void Cache_SeedAndClearControlReuse()
    {
        WithCache((path, cache, counters) =>
        {
            var initial = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default);
            cache.Seed(path, null, null, initial);
            cache.Evaluate(path, "", " ");
            Assert.Equal(1, counters.CaptureSnapshot().EvaluationCacheHits);
            Assert.Equal(0, counters.CaptureSnapshot().Evaluations);
            cache.Clear();
            cache.Evaluate(path, null, null);
            Assert.Equal(1, counters.CaptureSnapshot().Evaluations);
        });
    }

    [Fact]
    public void Cache_DetectsSameLengthEditsWithPreservedTimestamps()
    {
        WithCache((path, cache, counters) =>
        {
            var source = Path.Combine(Path.GetDirectoryName(path)!, "main.rvn");
            var timestamp = File.GetLastWriteTimeUtc(source);
            var first = cache.Evaluate(path, null, null);
            File.WriteAllText(source, "class Second {}");
            File.SetLastWriteTimeUtc(source, timestamp);
            var next = cache.Evaluate(path, null, null);
            Assert.Equal("class FirstX {}", first.Documents.Single().Text.ToString());
            Assert.Equal("class Second {}", next.Documents.Single().Text.ToString());
            Assert.Equal(1, counters.CaptureSnapshot().EvaluationCacheInvalidations);
        });
    }

    [Fact]
    public void Cache_RetriesAfterFailedEvaluation()
    {
        WithCache((path, cache, counters) =>
        {
            var original = File.ReadAllText(path);
            File.WriteAllText(path, """<Project><ItemGroup><RavenMacro Include="Old.rvnproj" /></ItemGroup></Project>""");
            Assert.Throws<InvalidDataException>(() => cache.Evaluate(path, null, null));
            File.WriteAllText(path, original);
            Assert.Single(cache.Evaluate(path, null, null).Documents);
            var snapshot = counters.CaptureSnapshot();
            Assert.Equal(2, snapshot.Evaluations);
            Assert.Equal(1, snapshot.EvaluationFailures);
            Assert.Equal(0, snapshot.EvaluationCacheHits);
        });
    }

    private static void WithCache(Action<string, MsBuildProjectEvaluationCache, ProjectSystemPerformanceInstrumentation> test)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(Path.Combine(root, "main.rvn"), "class FirstX {}");
            File.WriteAllText(path, """<Project><ItemGroup><Compile Include="main.rvn" /></ItemGroup></Project>""");
            var counters = new ProjectSystemPerformanceInstrumentation();
            test(path, new MsBuildProjectEvaluationCache(RavenProjectConventions.Default, counters), counters);
        }
        finally
        {
            DeleteDirectoryIfExists(root);
        }
    }
}
