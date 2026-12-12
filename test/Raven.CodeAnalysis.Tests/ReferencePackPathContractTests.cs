namespace Raven.CodeAnalysis.Tests;

[CollectionDefinition("Reference pack process state", DisableParallelization = true)]
public sealed class ReferencePackProcessStateCollection { }

[Collection("Reference pack process state")]
[Trait("Target", "DotNet")]
public sealed class ReferencePackPathContractTests
{
    [Fact]
    public void ExactVersionExcludesLongerPrefixMatches()
    {
        using var pack = new PackFixture();
        var exact = pack.Add("9.0.1", "net9.0");
        pack.Add("9.0.10", "net10.0");
        Assert.Equal(exact, ReferenceAssemblyPaths.GetReferenceAssemblyDir("9.0.1", packId: pack.Name));
        Assert.Null(ReferenceAssemblyPaths.GetReferenceAssemblyDir("9.0.1", "net10.0", pack.Name));
    }

    [Fact]
    public void LatestVersionUsesNumericCoreAndPrefersStable()
    {
        using var pack = new PackFixture();
        pack.Add("9.0.2", "net9.0");
        pack.Add("9.0.10-preview.1", "net9.0");
        pack.Add("invalid", "net99.0");
        var expected = pack.Add("9.0.10", "net9.0");
        Assert.Equal(expected, ReferenceAssemblyPaths.GetReferenceAssemblyDir(packId: pack.Name));
    }

    [Fact]
    public void NewestVersionWithoutRequestedFrameworkFallsBack()
    {
        using var pack = new PackFixture();
        pack.Add("10.0.0", "net10.0");
        var expected = pack.Add("9.0.9", "net9.0");
        Assert.Equal(expected, ReferenceAssemblyPaths.GetReferenceAssemblyDir(targetFramework: "net9.0", packId: pack.Name));
    }

    [Fact]
    public void VersionPrefixAndWildcardsPreserveFiltering()
    {
        using var pack = new PackFixture();
        pack.Add("9.0.2", "net9.0");
        var singleDigit = pack.Add("9.0.3", "net9.0");
        var newest = pack.Add("9.0.10", "net9.0");
        Assert.Equal(newest, ReferenceAssemblyPaths.GetReferenceAssemblyDir("9.0", "net9.*", pack.Name));
        Assert.Equal(singleDigit, ReferenceAssemblyPaths.GetReferenceAssemblyDir("9.0.?", "NET9.?", pack.Name));
        Assert.Equal(newest, ReferenceAssemblyPaths.GetReferenceAssemblyDir("9.*", "*", pack.Name));
    }

    [Fact]
    public void FrameworkRankUsesNumericVersionThenOrdinalTieBreak()
    {
        using var pack = new PackFixture();
        pack.Add("10.0.0", "net9.0");
        pack.Add("10.0.0", "net10.0");
        var expected = pack.Add("10.0.0", "net10.0-windows");
        Assert.Equal(expected, ReferenceAssemblyPaths.GetReferenceAssemblyDir(packId: pack.Name));
    }

    [Fact]
    public void PathsReturnOnlyDllFilesAndRuntimePathUsesSelectedDirectory()
    {
        using var pack = new PackFixture();
        var directory = pack.Add("10.0.0", "net10.0");
        var first = Path.Combine(directory, "First.dll");
        var runtime = Path.Combine(directory, "System.Runtime.dll");
        File.WriteAllText(first, "");
        File.WriteAllText(runtime, "");
        File.WriteAllText(Path.Combine(directory, "readme.txt"), "");
        Assert.Equal(new[] { first, runtime }.Order(), ReferenceAssemblyPaths.GetReferenceAssemblyPaths(packId: pack.Name).Order());
        Assert.Equal(runtime, ReferenceAssemblyPaths.GetRuntimeDll(packId: pack.Name));
    }

    [Fact]
    public void MissingPackHasNoDirectoryOrAssemblyPaths()
    {
        using var pack = new PackFixture();
        Assert.Null(ReferenceAssemblyPaths.GetReferenceAssemblyDir(packId: pack.Name));
        Assert.Empty(ReferenceAssemblyPaths.GetReferenceAssemblyPaths(packId: pack.Name));
        Assert.Throws<ArgumentNullException>(() => ReferenceAssemblyPaths.GetRuntimeDll(packId: pack.Name));
    }

    [Fact]
    public void ExplicitRootOrderPrecedesVersionRankingAcrossRoots()
    {
        using var pack = new PackFixture();
        var expected = pack.Add("9.0.0", "net9.0");
        pack.Add("99.0.0", "net99.0", secondary: true);
        Assert.Equal(expected, ReferenceAssemblyPaths.GetReferenceAssemblyDir(packId: pack.Name));
    }

    private sealed class PackFixture : IDisposable
    {
        private readonly string? _previousRoot = Environment.GetEnvironmentVariable("DOTNET_ROOT");
        private readonly string? _previousSecondary = Environment.GetEnvironmentVariable("DOTNET_ROOT(x86)");
        private readonly string _parent = Path.Combine(Path.GetTempPath(), "raven-pack-contract-" + Guid.NewGuid().ToString("N"));
        private readonly string _root;
        private readonly string _secondary;
        public string Name { get; } = "Raven.Port.Contract.Ref." + Guid.NewGuid().ToString("N");

        public PackFixture()
        {
            _root = Path.Combine(_parent, "primary");
            _secondary = Path.Combine(_parent, "secondary");
            Directory.CreateDirectory(_root);
            Directory.CreateDirectory(_secondary);
            Environment.SetEnvironmentVariable("DOTNET_ROOT", _root);
            Environment.SetEnvironmentVariable("DOTNET_ROOT(x86)", _secondary);
        }

        public string Add(string version, string framework, bool secondary = false)
        {
            var path = Path.Combine(secondary ? _secondary : _root, "packs", Name, version, "ref", framework);
            Directory.CreateDirectory(path);
            return path;
        }

        public void Dispose()
        {
            Environment.SetEnvironmentVariable("DOTNET_ROOT", _previousRoot);
            Environment.SetEnvironmentVariable("DOTNET_ROOT(x86)", _previousSecondary);
            Directory.Delete(_parent, recursive: true);
        }
    }
}
