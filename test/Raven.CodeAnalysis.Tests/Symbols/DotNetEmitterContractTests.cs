using System.Reflection;

using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class DotNetEmitterContractTests
{
    [Theory]
    [InlineData(true, false, false, "structural tuple")]
    [InlineData(false, true, false, "source Object")]
    [InlineData(false, false, true, "non-CLI")]
    [InlineData(true, true, true, "structural tuple")]
    public void UnsupportedInputsRejectBeforeCoreLookupOrWriting(bool tuples, bool sourceRoot, bool semantic, string message)
    {
        var services = new Services { UsesStructuralTuples = tuples, UsesSourceObjectRoot = sourceRoot, HasSemanticReferences = semantic };
        using var output = new MemoryStream();
        output.WriteByte(17);
        var result = new DotNetCompilationEmitter(services).Emit(output, null, null);
        Assert.False(result.Success);
        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("RAVT003", diagnostic.Id);
        Assert.Contains(message, diagnostic.GetMessage());
        Assert.Equal(0, services.CoreReads);
        Assert.Equal(0, services.Calls);
        Assert.Equal(new byte[] { 17 }, output.ToArray());
        Assert.Equal(1, output.Position);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DefaultCorePreservesOptionsAndCallerStreams(bool supplyOptions)
    {
        var services = new Services();
        var options = supplyOptions ? new EmitOptions(new AssemblyName("Explicit")) : null;
        using var output = new MemoryStream();
        using var debug = new MemoryStream();
        var result = new DotNetCompilationEmitter(services).Emit(output, debug, options);
        Assert.True(result.Success);
        Assert.Empty(result.Diagnostics);
        Assert.Same(options, services.Options);
        Assert.Same(output, services.Output);
        Assert.Same(debug, services.Debug);
        Assert.Equal(1, services.CoreReads);
        Assert.Equal(1, services.Calls);
        Assert.True(output.CanWrite);
        Assert.True(debug.CanWrite);
    }

    [Fact]
    public void SelectedMetadataIdentityRejectsConflictingOptionsWithoutWriting()
    {
        var services = new Services { Core = new AssemblyName("Selected, Version=1.0.0.0") };
        using var output = new MemoryStream();
        var result = new DotNetCompilationEmitter(services).Emit(output, null, new EmitOptions(new AssemblyName("Other")));
        Assert.False(result.Success);
        Assert.Contains("explicit emission options conflict", Assert.Single(result.Diagnostics).GetMessage());
        Assert.Equal(0, services.Calls);
        Assert.Equal(0, output.Length);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SelectedCoreProducesFreshOptionsAndRetainsResources(bool explicitIdentity)
    {
        var core = new AssemblyName("Selected, Version=1.0.0.0");
        var services = new Services { Core = core };
        var resource = new ResourceDescription("Data", () => throw new Exception("must stay lazy"), true);
        var options = new EmitOptions(explicitIdentity ? core : null).WithManifestResources([resource]);
        using var output = new MemoryStream();
        var result = new DotNetCompilationEmitter(services).Emit(output, null, options);
        Assert.True(result.Success);
        Assert.NotSame(options, services.Options);
        Assert.Equal(core.FullName, services.Options!.TargetCoreLibraryIdentity!.FullName);
        Assert.Same(resource, Assert.Single(services.Options.ManifestResources));
        if (!explicitIdentity)
            Assert.Null(options.TargetCoreLibraryIdentity);
        core.Name = "Mutated";
        Assert.Equal("Selected", services.Options.TargetCoreLibraryIdentity.Name);
    }

    [Fact]
    public void SelectedCoreCreatesOptionsWhenNoneWereRequested()
    {
        var services = new Services { Core = new AssemblyName("Selected") };
        using var output = new MemoryStream();
        Assert.True(new DotNetCompilationEmitter(services).Emit(output, null, null).Success);
        Assert.Equal("Selected", services.Options!.TargetCoreLibraryIdentity!.Name);
    }

    [Fact]
    public void EachCallDispatchesAndPropagatesGeneratorFailureWithoutClosingStreams()
    {
        var services = new Services();
        var emitter = new DotNetCompilationEmitter(services);
        using var output = new MemoryStream();
        Assert.True(emitter.Emit(output, null, null).Success);
        Assert.True(emitter.Emit(output, null, null).Success);
        services.Failure = new IOException("artifact failure");
        Assert.Same(services.Failure, Assert.Throws<IOException>(() => emitter.Emit(output, null, null)));
        Assert.Equal(3, services.Calls);
        Assert.True(output.CanWrite);
    }

    private sealed class Services : DotNetEmissionServices
    {
        public bool UsesStructuralTuples { get; init; }
        public bool UsesSourceObjectRoot { get; init; }
        public bool HasSemanticReferences { get; init; }
        internal AssemblyName? Core { get; init; }
        internal int CoreReads { get; private set; }
        internal int Calls { get; private set; }
        internal Stream? Output { get; private set; }
        internal Stream? Debug { get; private set; }
        internal EmitOptions? Options { get; private set; }
        internal IOException? Failure { get; set; }

        public AssemblyName? SelectedCoreIdentity { get { CoreReads++; return Core; } }

        public void EmitArtifact(Stream output, Stream? debugOutput, EmitOptions? options)
        {
            Calls++;
            Output = output;
            Debug = debugOutput;
            Options = options;
            if (Failure is not null)
                throw Failure;
        }
    }
}
