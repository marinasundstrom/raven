using Raven.CodeAnalysis.Scripting;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ScriptReferenceContractTests
{
    [Fact]
    public void OptionsExposeOnlyReadOnlyStateAndFactoryConstruction()
    {
        Assert.Empty(typeof(ScriptOptions).GetConstructors());
        Assert.Null(typeof(ScriptOptions).GetProperty(nameof(ScriptOptions.MetadataReferences))!.SetMethod);
        Assert.Null(typeof(ScriptOptions).GetProperty(nameof(ScriptOptions.Default))!.SetMethod);
    }

    [Fact]
    public void DefaultsIncludePlatformAndLoadedAssembliesOnce()
    {
        var options = ScriptOptions.Default;
        Assert.Same(options, ScriptOptions.Default);
        var paths = options.MetadataReferences.Cast<PortableExecutableReference>().Select(r => r.FilePath).ToArray();
        Assert.Equal(paths.Length, paths.Distinct(StringComparer.OrdinalIgnoreCase).Count());
        Assert.Contains(typeof(object).Assembly.Location, paths);
        Assert.Contains(typeof(ScriptReferenceContractTests).Assembly.Location, paths);
    }

    [Fact]
    public void RuntimeReferencesNormalizeAliasesAndIgnoreMissingFiles()
    {
        using var directory = new TemporaryDirectory();
        var path = Path.Combine(directory.Path, "extra.dll");
        File.WriteAllBytes(path, []);
        var alias = Path.Combine(directory.Path, ".", "extra.dll");
        var missing = Path.Combine(directory.Path, "missing.dll");
        var references = RuntimeMetadataReferenceResolver.CreateReferences([
            MetadataReference.CreateFromFile(alias), MetadataReference.CreateFromFile(path),
            MetadataReference.CreateFromFile(missing), MetadataReference.CreateFromFile(" ")]);
        var paths = references.Cast<PortableExecutableReference>().Select(r => r.FilePath);
        Assert.Equal(path, Assert.Single(paths.Where(p => p.StartsWith(directory.Path, StringComparison.Ordinal))));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyDiscoveredRuntimeFilesCanVanishBeforeMetadataLoad(bool deleteDirectory)
    {
        using var directory = new TemporaryDirectory();
        var folder = Directory.CreateDirectory(Path.Combine(directory.Path, "plugin"));
        var path = Path.Combine(folder.FullName, "plugin.dll");
        File.Copy(typeof(ScriptReferenceContractTests).Assembly.Location, path);
        var explicitFile = MetadataReference.CreateFromFile(path);
        var discovered = RuntimeMetadataReferenceResolver.CreateReferencesFromPaths([path], null);
        var requested = RuntimeMetadataReferenceResolver.CreateReferencesFromPaths([path], [explicitFile]);
        Assert.Single(discovered);
        Assert.Single(requested);
        if (deleteDirectory)
            folder.Delete(recursive: true);
        else
            File.Delete(path);

        var core = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        Compilation Create(MetadataReference reference) =>
            Compilation.Create("Transient", [], [core, reference], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var compilation = Create(discovered[0]);
        Assert.NotNull(compilation.GetAssemblyOrModuleSymbol(core));
        Assert.Null(compilation.GetAssemblyOrModuleSymbol(discovered[0]));

        foreach (var reference in new[] { explicitFile, requested[0] })
        {
            var failure = Record.Exception(() => Create(reference).GetAssemblyOrModuleSymbol(core));
            if (deleteDirectory)
                Assert.IsType<DirectoryNotFoundException>(failure);
            else
                Assert.IsType<FileNotFoundException>(failure);
        }
    }

    [Fact]
    public void SubmissionSkipsVanishedRuntimePathsButKeepsExplicitReferences()
    {
        using var directory = new TemporaryDirectory();
        var path = Path.Combine(directory.Path, "transient.dll");
        File.WriteAllBytes(path, []);
        var transient = MetadataReference.CreateFromFile(path);
        var platform = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        var appended = MetadataReference.CreateFromFile(path);
        var snapshot = System.Collections.Immutable.ImmutableArray.Create<MetadataReference>(
            transient, platform, appended, appended);
        Assert.Equal(snapshot.ToArray(), RuntimeMetadataReferenceResolver.ForSubmission(snapshot, 2));

        File.Delete(path);
        var current = RuntimeMetadataReferenceResolver.ForSubmission(snapshot, 2);
        Assert.Equal(3, current.Length);
        Assert.Same(platform, current[0]);
        Assert.Same(appended, current[1]);
        Assert.Same(appended, current[2]);
        Assert.Same(transient, snapshot[0]);
    }

    [Fact]
    public void AppendingReferencesPreservesOrderDuplicatesAndOriginalOptions()
    {
        var original = ScriptOptions.Default;
        var count = original.MetadataReferences.Length;
        var first = MetadataReference.CreateFromFile("first.dll");
        var second = MetadataReference.CreateFromFile("second.dll");
        var updated = original.AddReferences(first, second, first);
        Assert.Equal(count, original.MetadataReferences.Length);
        Assert.Equal(count + 3, updated.MetadataReferences.Length);
        Assert.Same(first, updated.MetadataReferences[count]);
        Assert.Same(second, updated.MetadataReferences[count + 1]);
        Assert.Same(first, updated.MetadataReferences[count + 2]);
    }

    [Fact]
    public void InvalidReferenceArgumentsIdentifyTheParameter()
    {
        Assert.Throws<ArgumentNullException>("references", () => ScriptOptions.Default.AddReferences(null!));
        Assert.Throws<ArgumentException>("references", () => ScriptOptions.Default.AddReferences([null!]));
    }

    private sealed class TemporaryDirectory : IDisposable
    {
        public string Path { get; } = Directory.CreateTempSubdirectory("raven-script-").FullName;

        public void Dispose() => Directory.Delete(Path, recursive: true);
    }
}
