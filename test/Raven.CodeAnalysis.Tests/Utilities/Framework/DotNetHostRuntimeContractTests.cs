using System.Reflection;
using System.Runtime.CompilerServices;
using System.Runtime.Loader;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DotNetHostRuntimeContractTests
{
    private sealed class UnreadableAssembly : Assembly
    {
        public override AssemblyName GetName() => throw new BadImageFormatException();
    }

    [Fact]
    public void WarmLoadedAssemblyScansDoNotAllocateForHitsOrMisses()
    {
        var expected = typeof(DotNetHostRuntimeContractTests).Assembly;
        Assembly[] loaded = [typeof(object).Assembly, expected];
        var name = expected.GetName().Name!.ToUpperInvariant();
        const string missing = "Raven.Missing.Assembly";
        Assert.Same(expected, DotNetHostRuntime.FindLoadedAssembly(loaded, name));
        Assert.Null(DotNetHostRuntime.FindLoadedAssembly(loaded, missing));

        var before = GC.GetAllocatedBytesForCurrentThread();
        var correct = true;
        for (var i = 0; i < 1000; i++)
        {
            correct &= ReferenceEquals(expected, DotNetHostRuntime.FindLoadedAssembly(loaded, name));
            correct &= DotNetHostRuntime.FindLoadedAssembly(loaded, missing) is null;
        }
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;

        Assert.True(correct);
        Assert.Equal(0, allocated);
    }

    [Fact]
    public void LoadedAssemblyScansRespectCurrentOrderAndAllowCollection()
    {
        var weak = CheckCollectibleAssemblyLookup();
        for (var i = 0; weak.IsAlive && i < 10; i++)
        {
            GC.Collect();
            GC.WaitForPendingFinalizers();
        }

        Assert.False(weak.IsAlive);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static WeakReference CheckCollectibleAssemblyLookup()
    {
        var original = typeof(DotNetHostRuntimeContractTests).Assembly;
        var name = original.GetName().Name!;
        var context = new AssemblyLoadContext(null, isCollectible: true);
        try
        {
            Assert.Null(DotNetHostRuntime.FindLoadedAssembly([], name));
            var copy = context.LoadFromAssemblyPath(original.Location);
            Assert.Same(copy, DotNetHostRuntime.FindLoadedAssembly([copy, original], name));
            Assert.Same(original, DotNetHostRuntime.FindLoadedAssembly([original, copy], name));
            Assert.Same(copy, DotNetHostRuntime.FindLoadedAssembly([copy], name));
            return new WeakReference(copy);
        }
        finally
        {
            context.Unload();
        }
    }

    [Fact]
    public void DotNet_LoadedAssemblyLookupSkipsUnreadableIdentities()
    {
        var unreadable = new UnreadableAssembly();
        var expected = typeof(DotNetHostRuntimeContractTests).Assembly;
        var name = expected.GetName().Name!.ToUpperInvariant();
        Assert.Same(expected, DotNetHostRuntime.FindLoadedAssembly([unreadable, expected], name));
        Assert.Null(DotNetHostRuntime.FindLoadedAssembly([unreadable], name));
        Assert.Throws<BadImageFormatException>(() => new DotNetHostRuntime().RegisterRuntimeAssembly(unreadable));
    }

    [Fact]
    public void LocalRegisteredPathsRemainIndependentOfLaterSharedRegistration()
    {
        var name = "RavenHostPath_" + Guid.NewGuid().ToString("N");
        var firstPath = Path.Combine(Path.GetTempPath(), name, "first.dll");
        var secondPath = Path.Combine(Path.GetTempPath(), name, "second.dll");
        var first = new DotNetHostRuntime();
        var second = new DotNetHostRuntime();
        first.RegisterMetadataAssemblyPath(name, firstPath);
        second.RegisterMetadataAssemblyPath(name, secondPath);

        Assert.Contains(firstPath, first.GetHostMetadataAssemblyPaths());
        Assert.Equal(firstPath, first.GetRegisteredMetadataAssemblyPath(name));
        Assert.Equal(secondPath, second.GetRegisteredMetadataAssemblyPath(name));

        var later = new DotNetHostRuntime();
        Assert.Contains(secondPath, later.GetHostMetadataAssemblyPaths());
        Assert.Equal(secondPath, later.GetRegisteredMetadataAssemblyPath(name));
        Assert.Equal(firstPath, first.GetRegisteredMetadataAssemblyPath(name));
    }

    [Fact]
    public void RuntimeRegistrationReusesLoadedAssemblyAndResolvesItsTypes()
    {
        var host = new DotNetHostRuntime();
        var assembly = typeof(DotNetHostRuntimeContractTests).Assembly;
        Assert.Same(assembly, host.RegisterRuntimeAssembly(assembly, assembly.Location));
        Assert.Same(assembly, host.RegisterRuntimeAssembly(assembly));
        Assert.Same(typeof(DotNetHostRuntimeContractTests), host.ResolveRuntimeType(typeof(DotNetHostRuntimeContractTests).FullName!));
        Assert.Same(typeof(string), host.ResolveRuntimeType("System.String"));
        Assert.Null(host.ResolveRuntimeType("Raven.Missing_" + Guid.NewGuid().ToString("N")));

        var later = new DotNetHostRuntime();
        _ = later.GetHostMetadataAssemblyPaths();
        Assert.Same(typeof(DotNetHostRuntimeContractTests), later.ResolveRuntimeType(typeof(DotNetHostRuntimeContractTests).FullName!));
    }

    [Fact]
    public void MetadataCoreMapsToHostTypesWithoutBecomingAnExecutableAssembly()
    {
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
        var session = DotNetMetadataSession.Create(DotNetMetadataReferenceSet.Create(paths), "System.Runtime");
        var metadataAssembly = session.CoreAssembly;
        var host = new DotNetHostRuntime();
        var runtimeAssembly = host.RegisterRuntimeAssembly(metadataAssembly);
        Assert.NotNull(runtimeAssembly);
        Assert.NotSame(metadataAssembly, runtimeAssembly);
        Assert.Same(runtimeAssembly, host.RegisterRuntimeAssembly(metadataAssembly));
        var metadataType = metadataAssembly.GetType("System.String", throwOnError: true)!.GetTypeInfo();
        Assert.Same(typeof(string), host.ResolveRuntimeType(metadataType));
        Assert.NotSame(typeof(string), metadataType);
    }

    [Fact]
    public void EmitCoreResolutionAndMetadataHostAdapterPreserveRuntimeOwnership()
    {
        var host = new DotNetHostRuntime();
        Assert.Same(typeof(object).Assembly, host.RuntimeCoreAssembly);
        Assert.Equal("System.Runtime", host.ResolveEmitCoreAssembly()!.GetName().Name);
        DotNetMetadataHost adapter = host;
        var name = "RavenAdapter_" + Guid.NewGuid().ToString("N");
        var path = Path.Combine(Path.GetTempPath(), name + ".dll");
        adapter.RegisterMetadataAssemblyPath(name, path);
        Assert.Equal(path, adapter.GetRegisteredMetadataAssemblyPath(name));
        Assert.Contains(path, adapter.GetHostMetadataAssemblyPaths());
        adapter.RegisterRuntimeAssembly(typeof(string).Assembly);
        Assert.Same(typeof(string), host.ResolveRuntimeType("System.String"));
    }

    [Fact]
    public void ImportedNamedTypeResolvesThroughItsOwningAssembly()
    {
        var loader = Symbols.ReflectionLoaderContractTests.CreateLoader();
        var symbol = Assert.IsAssignableFrom<Raven.CodeAnalysis.Symbols.PENamedTypeSymbol>(
            loader.ResolveType(typeof(string)));
        var host = new DotNetHostRuntime();
        Assert.Same(typeof(string), host.ResolveRuntimeType(symbol));
    }

    [Fact]
    public void RuntimeTypeLookupRejectsNullInputs()
    {
        var host = new DotNetHostRuntime();
        Assert.Throws<ArgumentNullException>(() => host.ResolveRuntimeType((string)null!));
        Assert.Throws<ArgumentNullException>(() => host.ResolveRuntimeType((System.Reflection.TypeInfo)null!));
        Assert.Throws<ArgumentException>(() => host.ResolveRuntimeType(""));
        Assert.Null(host.RegisterRuntimeAssembly(null));
    }
}
