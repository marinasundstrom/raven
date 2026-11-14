using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DotNetHostRuntimeContractTests
{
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
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
        var compilation = Compilation.Create("HostSymbolContract", syntaxTrees: [],
            references: paths.Select(path => MetadataReference.CreateFromFile(path)).ToArray(),
            options: CompilationOptions.DotNet);
        var symbol = Assert.IsAssignableFrom<Raven.CodeAnalysis.Symbols.PENamedTypeSymbol>(
            compilation.GetSpecialType(SpecialType.System_String));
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
