using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class DotNetSemanticLoaderContractTests
{
    [Fact]
    public void ExplicitReferencesDoNotEnumerateHostFallbacks()
    {
        var host = new Host();
        var session = Open(host);
        Assert.Equal(typeof(object).Assembly.GetName().Name, session.CoreAssembly.GetName().Name);
        Assert.Equal(0, host.FallbackReads);
        Assert.Contains(host.SharedPaths, entry => entry.Path == CorePath);
    }

    [Fact]
    public void HostAssistedReferencesDeduplicateFallbackPaths()
    {
        var fallback = typeof(Enumerable).Assembly.Location;
        var host = new Host { FallbackPaths = [CorePath, fallback, fallback, "", "missing.dll"] };
        DotNetSemanticDataLoader.OpenSession([MetadataReference.CreateFromFile(CorePath)], null, host, null);
        Assert.Equal(1, host.FallbackReads);
        Assert.Single(host.SharedPaths.Where(entry => entry.Path == CorePath));
        Assert.Single(host.SharedPaths.Where(entry => entry.Path == fallback));
        Assert.DoesNotContain(host.SharedPaths, entry => entry.Path == "missing.dll");
    }

    [Fact]
    public void MatchingInputsReuseSessionWithoutRepeatingSharedRegistration()
    {
        var host = new Host();
        var first = Open(host);
        var registrations = host.SharedPaths.Count;
        Assert.Same(first, Open(host, first));
        Assert.Equal(registrations, host.SharedPaths.Count);
    }

    [Fact]
    public void ReusedSessionRegistersImageNameWithNewHostWithoutReopeningFile()
    {
        var path = Path.GetTempFileName();
        try
        {
            File.Copy(CorePath, path, overwrite: true);
            var reference = MetadataReference.CreateFromFile(path);
            var options = new MetadataImportOptions();
            var host = new Host();
            var first = DotNetSemanticDataLoader.OpenSession([reference], options, host, null);
            var original = Create(first, host).LoadReference(reference);
            Assert.NotNull(original);

            var nextHost = new Host();
            var reused = DotNetSemanticDataLoader.OpenSession([reference], options, nextHost, first);
            Assert.Same(first, reused);
            File.Delete(path);
            var current = Create(reused, nextHost).LoadReference(reference);
            Assert.NotNull(current);
            Assert.NotSame(original, current);
            Assert.Equal((typeof(object).Assembly.GetName().Name!, path), Assert.Single(nextHost.MetadataPaths));
            Assert.Contains(path, nextHost.RuntimePaths);
            Assert.Throws<TargetInitializationException>(() =>
                DotNetSemanticDataLoader.OpenSession([reference], options, new Host(), reused));
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Fact]
    public void CoreDiscoveryRequiresMatchingOrderedInputsAndOptions()
    {
        var other = typeof(Enumerable).Assembly.Location;
        var options = new MetadataImportOptions();
        var session = DotNetSemanticDataLoader.OpenSession(
            [MetadataReference.CreateFromFile(other), MetadataReference.CreateFromFile(CorePath)],
            options, new Host(), null);
        var inputs = DotNetMetadataInputSnapshot.Capture([other, CorePath], options);
        Assert.Equal(typeof(object).Assembly.FullName, session.GetDiscoveredCoreName(inputs));
        Assert.Null(session.GetDiscoveredCoreName(DotNetMetadataInputSnapshot.Capture([CorePath, other], options)));
        Assert.Null(session.GetDiscoveredCoreName(DotNetMetadataInputSnapshot.Capture([other, CorePath], null)));
    }

    [Fact]
    public void EarlierUnavailableCoreIsRetriedEvenWhenFileStampsMatch()
    {
        var path = Path.GetTempFileName();
        try
        {
            using (var assembly = Mono.Cecil.AssemblyDefinition.CreateAssembly(
                new Mono.Cecil.AssemblyNameDefinition("EarlierCore", new Version(1, 0)),
                "EarlierCore", Mono.Cecil.ModuleKind.Dll))
            {
                assembly.MainModule.Types.Add(new Mono.Cecil.TypeDefinition("System", "Object",
                    Mono.Cecil.TypeAttributes.Public | Mono.Cecil.TypeAttributes.Class));
                assembly.Write(path);
            }

            MetadataReference[] references = [MetadataReference.CreateFromFile(path), MetadataReference.CreateFromFile(CorePath)];
            var options = new MetadataImportOptions();
            var inputs = DotNetMetadataInputSnapshot.Capture([path, CorePath], options);
            DotNetMetadataSession first;
            using (File.Open(path, FileMode.Open, FileAccess.Read, FileShare.None))
            {
                first = DotNetSemanticDataLoader.OpenSession(references, options, new Host(), null);
                Assert.Equal(typeof(object).Assembly.FullName, first.CoreAssembly.FullName);
                Assert.Null(first.GetDiscoveredCoreName(inputs));
            }

            Assert.True(inputs.Matches(DotNetMetadataInputSnapshot.Capture([path, CorePath], options)));
            var current = DotNetSemanticDataLoader.OpenSession(references, options, new Host(), first);
            Assert.NotSame(first, current);
            Assert.Equal("EarlierCore", current.CoreAssembly.GetName().Name);
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Fact]
    public void HostFallbackIsNotAReferenceCoreDiscovery()
    {
        var session = DotNetSemanticDataLoader.OpenSession([], null, new Host(), null);
        Assert.Null(session.GetDiscoveredCoreName(DotNetMetadataInputSnapshot.Capture([], null)));
    }

    [Fact]
    public void ExplicitEmptyReferencesReportMissingCore()
    {
        var host = new Host();
        var exception = Assert.Throws<TargetInitializationException>(() =>
            DotNetSemanticDataLoader.OpenSession([], new MetadataImportOptions(), host, null));
        Assert.Contains("System.Object", exception.Message);
        Assert.Empty(host.SharedPaths);
        Assert.Equal(0, host.FallbackReads);
    }

    [Fact]
    public void LoaderInternsAssemblySymbolsAndRegistersExplicitPath()
    {
        var host = new Host();
        var session = Open(host);
        var loader = Create(session, host);
        var reference = MetadataReference.CreateFromFile(CorePath);
        var first = Assert.IsType<PEAssemblySymbol>(loader.LoadReference(reference));
        Assert.Same(first, loader.LoadReference(reference));
        Assert.Equal(CorePath, first.AssemblyPath);
        Assert.Single(host.MetadataPaths);
        Assert.Equal(CorePath, host.MetadataPaths[0].Path);
        Assert.Contains(host.RuntimePaths, path => path == CorePath);
        Assert.NotNull(first.GetTypeByMetadataName("System.String"));
    }

    [Fact]
    public void SharedSessionDoesNotShareAssemblySymbolsBetweenLoaders()
    {
        var host = new Host();
        var session = Open(host);
        var first = Create(session, host).LoadReference(MetadataReference.CreateFromFile(CorePath));
        var second = Create(session, host).LoadReference(MetadataReference.CreateFromFile(CorePath));
        Assert.NotNull(first);
        Assert.NotNull(second);
        Assert.NotSame(first, second);
        Assert.NotSame(first.GlobalNamespace, second.GlobalNamespace);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SharedSessionPreservesManifestOrderCyclesAndLoaderOwnership(bool missingDependency)
    {
        var directory = Directory.CreateTempSubdirectory();
        try
        {
            var root = WriteImage("Root", missingDependency ? ["Left", "Missing", "Right"] : ["Left", "Right"]);
            var left = WriteImage("Left", "Root");
            var right = WriteImage("Right", "Left");
            var session = DotNetSemanticDataLoader.OpenSession(
                [MetadataReference.CreateFromFile(CorePath), root, left, right], new MetadataImportOptions(), new Host(), null);

            var first = LoadGraph();
            Assert.Equal(!missingDependency, session.TryGetResolvedReferences(first.GetAssemblyInfo(), out _));
            var second = LoadGraph();
            Assert.Same(first.GetAssemblyInfo(), second.GetAssemblyInfo());
            Assert.NotSame(first.PrimaryModule, second.PrimaryModule);
            Assert.NotSame(first.PrimaryModule.ReferencedAssemblySymbols[0], second.PrimaryModule.ReferencedAssemblySymbols[0]);

            PEAssemblySymbol LoadGraph()
            {
                var host = new Host();
                var loader = Create(session, host);
                var symbol = Assert.IsType<PEAssemblySymbol>(loader.LoadReference(root));
                var references = symbol.PrimaryModule.ReferencedAssemblySymbols;
                Assert.Equal(["Left", "Right"], references.Select(reference => reference.Name));
                var firstChild = Assert.IsType<PEAssemblySymbol>(references[0]);
                var secondChild = Assert.IsType<PEAssemblySymbol>(references[1]);
                Assert.Same(symbol, Assert.Single(firstChild.PrimaryModule.ReferencedAssemblySymbols));
                Assert.Same(firstChild, Assert.Single(secondChild.PrimaryModule.ReferencedAssemblySymbols));
                Assert.Equal([root.FilePath, null, null], host.RuntimePaths);
                Assert.Same(firstChild, loader.LoadReference(left));
                Assert.Equal(left.FilePath, firstChild.AssemblyPath);
                Assert.Equal(left.FilePath, host.RuntimePaths.Last());
                return symbol;
            }
        }
        finally
        {
            directory.Delete(recursive: true);
        }

        PortableExecutableReference WriteImage(string name, params string[] references)
        {
            var version = new Version(1, 0, 0, 0);
            using var image = Mono.Cecil.AssemblyDefinition.CreateAssembly(
                new Mono.Cecil.AssemblyNameDefinition(name, version), name, Mono.Cecil.ModuleKind.Dll);
            foreach (var reference in references)
                image.MainModule.AssemblyReferences.Add(new Mono.Cecil.AssemblyNameReference(reference, version));
            var path = Path.Combine(directory.FullName, name + ".dll");
            image.Write(path);
            return MetadataReference.CreateFromFile(path);
        }
    }

    [Fact]
    public void InvalidManagedInputIsOmittedWithoutRuntimeRegistration()
    {
        var path = Path.GetTempFileName();
        try
        {
            File.WriteAllText(path, "not a CLI image");
            var host = new Host();
            var loader = Create(Open(host), host);
            Assert.Null(loader.LoadReference(MetadataReference.CreateFromFile(path)));
            Assert.Empty(host.RuntimePaths);
        }
        finally
        {
            File.Delete(path);
        }
    }

    private static string CorePath => typeof(object).Assembly.Location;

    private static DotNetMetadataSession Open(Host host, DotNetMetadataSession? previous = null)
        => DotNetSemanticDataLoader.OpenSession([MetadataReference.CreateFromFile(CorePath)],
            new MetadataImportOptions(), host, previous);

    private static DotNetSemanticDataLoader Create(DotNetMetadataSession session, Host host)
        => new(session, ReflectionLoaderContractTests.CreateLoader(session.ReadInterfaces), host);

    private sealed class Host : DotNetMetadataHost
    {
        internal string[] FallbackPaths { get; init; } = [];
        internal int FallbackReads { get; private set; }
        internal List<(string Name, string Path)> SharedPaths { get; } = [];
        internal List<(string Name, string Path)> MetadataPaths { get; } = [];
        internal List<string?> RuntimePaths { get; } = [];

        public IEnumerable<string> GetHostMetadataAssemblyPaths()
        {
            FallbackReads++;
            return FallbackPaths;
        }

        public void RegisterSharedMetadataAssemblyPath(string name, string path) => SharedPaths.Add((name, path));

        public void RegisterMetadataAssemblyPath(string name, string path) => MetadataPaths.Add((name, path));

        public string? GetRegisteredMetadataAssemblyPath(string name)
            => MetadataPaths.FirstOrDefault(entry => entry.Name == name).Path;

        public void RegisterRuntimeAssembly(Assembly assembly, string? explicitPath = null) => RuntimePaths.Add(explicitPath);
    }
}
