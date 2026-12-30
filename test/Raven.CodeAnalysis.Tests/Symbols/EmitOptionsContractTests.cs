using System.Reflection;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class EmitOptionsContractTests
{
    [Fact]
    public void OptionsCopyResourcesAndPreserveThemAcrossOtherOptions()
    {
        var resource = new ResourceDescription("data", () => throw new InvalidOperationException("must remain lazy"), true);
        var input = new[] { resource };
        var original = new EmitOptions();
        var options = original.WithManifestResources(input);
        input[0] = new ResourceDescription("other", () => new MemoryStream(), false);
        Assert.Empty(original.ManifestResources);
        Assert.Same(resource, Assert.Single(options.ManifestResources));
        Assert.Same(resource, Assert.Single(options.WithBackend(null).WithTargetCoreLibraryIdentity(new AssemblyName("Core")).ManifestResources));
        Assert.Throws<ArgumentException>(() => options.WithManifestResources([resource, resource]));
        Assert.Throws<ArgumentException>(() => options.WithManifestResources([null!]));
        Assert.Throws<ArgumentNullException>(() => options.WithManifestResources(null!));
        Assert.Empty(options.WithManifestResources([]).ManifestResources);
    }

    [Fact]
    public void DefaultsSelectTargetPolicyAndEmptyResources()
    {
        var options = new EmitOptions();
        Assert.Null(options.TargetCoreLibraryIdentity);
        Assert.Null(options.Backend);
        Assert.False(options.ManifestResources.IsDefault);
        Assert.Empty(options.ManifestResources);
    }

    [Fact]
    public void CoreIdentityIsSnapshottedAndReturnedAsDefensiveCopies()
    {
        var identity = new AssemblyName("Core, Version=1.2.3.4, Culture=neutral, PublicKeyToken=null");
        var expected = identity.FullName;
        var options = new EmitOptions(identity);
        identity.Name = "Changed";
        var returned = options.TargetCoreLibraryIdentity!;
        returned.Version = new Version(9, 0);
        Assert.Equal(expected, options.TargetCoreLibraryIdentity!.FullName);
        Assert.NotSame(returned, options.TargetCoreLibraryIdentity);
        Assert.Equal(expected, options.WithBackend(null).TargetCoreLibraryIdentity!.FullName);
        Assert.Equal(expected, options.WithManifestResources([]).TargetCoreLibraryIdentity!.FullName);
        Assert.Null(options.WithTargetCoreLibraryIdentity(null).TargetCoreLibraryIdentity);
        Assert.Equal(expected, options.TargetCoreLibraryIdentity.FullName);
    }

    [Fact]
    public void CopiesRetainBackendIdentityAndProvidersRemainLazy()
    {
        var backend = new Backend();
        var calls = 0;
        var resource = new ResourceDescription("Data", () => { calls++; return new MemoryStream(); }, true);
        var original = new EmitOptions(new AssemblyName("Core")).WithBackend(backend);
        var copied = original.WithManifestResources([resource]);
        Assert.Same(backend, copied.Backend);
        Assert.Same(backend, copied.WithTargetCoreLibraryIdentity(new AssemblyName("Other")).Backend);
        Assert.Null(copied.WithBackend(null).Backend);
        Assert.Same(backend, original.Backend);
        Assert.Equal(0, calls);
        Assert.Equal(0, backend.Calls);
    }

    [Fact]
    public void ResourceNamesAreOrdinalAndEnumerationIsSinglePass()
    {
        var enumerations = 0;
        IEnumerable<ResourceDescription> Resources()
        {
            enumerations++;
            yield return new("Data", () => throw new Exception(), true);
            yield return new("data", () => throw new Exception(), false);
        }
        var options = new EmitOptions().WithManifestResources(Resources());
        Assert.Equal(1, enumerations);
        Assert.Equal(new[] { "Data", "data" }, options.ManifestResources.Select(r => r.ResourceName));
        Assert.Equal(1, enumerations);
    }

    [Fact]
    public void IncompleteCoreIdentityRetainsValidationWhenCopied()
    {
        var options = new EmitOptions(new AssemblyName());
        Assert.Throws<ArgumentException>(() => options.TargetCoreLibraryIdentity);
        Assert.Throws<ArgumentException>(() => options.WithBackend(null));
        Assert.Throws<ArgumentException>(() => options.WithManifestResources([]));
        Assert.Null(options.WithTargetCoreLibraryIdentity(null).TargetCoreLibraryIdentity);
    }

    private sealed class Backend : ICompilationEmissionBackend
    {
        internal int Calls { get; private set; }

        public EmitResult Emit(Compilation compilation, Stream output, Stream? debugOutput, EmitOptions options)
        {
            Calls++;
            return new EmitResult(true, []);
        }
    }
}
