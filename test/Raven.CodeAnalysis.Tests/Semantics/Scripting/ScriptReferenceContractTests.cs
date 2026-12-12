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
