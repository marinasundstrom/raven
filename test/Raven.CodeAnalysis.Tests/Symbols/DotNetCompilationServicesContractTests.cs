using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class DotNetCompilationServicesContractTests
{
    private static DotNetCompilationServices Create(IEnumerable<MetadataReference> references)
        => new(references, new MetadataImportOptions(),
            MetadataSymbolFixture.Make<ReflectionTypeServices>(SymbolKind.Assembly, "Services"), new EmissionServices());

    private static MetadataReference CoreReference => MetadataReference.CreateFromFile(typeof(object).Assembly.Location);

    [Fact]
    public void ConstructionAndProjectorAccessDoNotEnumerateReferences()
    {
        var reads = 0;
        IEnumerable<MetadataReference> References()
        {
            reads++;
            yield return CoreReference;
        }
        var services = Create(References());
        Assert.Null(services.CoreAssembly);
        Assert.Null(services.RuntimeCoreAssembly);
        Assert.Null(services.EmitCoreAssembly);
        Assert.Same(services.ReflectionTypeLoader, services.ReflectionTypeLoader);
        Assert.Equal(0, reads);
        services.BeginSetup();
        Assert.Same(typeof(object).Assembly, services.RuntimeCoreAssembly);
        Assert.Same(services.RuntimeCoreAssembly, services.EmitCoreAssembly);
        Assert.Equal(0, reads);
        var loader = services.InitializeSemanticData();
        Assert.Equal(1, reads);
        Assert.NotNull(loader.LoadReference(CoreReference));
        Assert.NotNull(services.CoreAssembly);
        Assert.NotSame(services.RuntimeCoreAssembly, services.CoreAssembly);
    }

    [Fact]
    public void ReuseSharesMetadataButRetainsIndependentHostProjectorAndSymbols()
    {
        var first = Create([CoreReference]);
        first.BeginSetup();
        var firstLoader = first.InitializeSemanticData();
        var firstAssembly = firstLoader.LoadReference(CoreReference);
        var second = Create([CoreReference]);
        second.AdoptMetadataReuseFrom(first);
        second.BeginSetup();
        var secondLoader = second.InitializeSemanticData();
        Assert.Same(first.CoreAssembly, second.CoreAssembly);
        Assert.NotSame(first.HostRuntime, second.HostRuntime);
        Assert.NotSame(first.ReflectionTypeLoader, second.ReflectionTypeLoader);
        Assert.NotSame(firstLoader, secondLoader);
        var secondAssembly = secondLoader.LoadReference(CoreReference);
        Assert.NotNull(firstAssembly);
        Assert.NotNull(secondAssembly);
        Assert.NotSame(firstAssembly, secondAssembly);
    }

    [Fact]
    public void ChangedInputsCannotBypassCoreValidationThroughReuse()
    {
        var first = Create([CoreReference]);
        first.BeginSetup();
        first.InitializeSemanticData();
        var second = Create([]);
        second.AdoptMetadataReuseFrom(first);
        second.BeginSetup();
        Assert.Throws<TargetInitializationException>(() => second.InitializeSemanticData());
        Assert.Null(second.CoreAssembly);
        Assert.Same(typeof(object).Assembly, second.RuntimeCoreAssembly);
        Assert.Same(second.RuntimeCoreAssembly, second.EmitCoreAssembly);
    }

    [Fact]
    public void EmissionRemainsIndependentOfMetadataSetupAndPreservesCallerInputs()
    {
        var reads = 0;
        IEnumerable<MetadataReference> References()
        {
            reads++;
            yield return CoreReference;
        }
        var emission = new EmissionServices();
        var services = new DotNetCompilationServices(References(), null,
            MetadataSymbolFixture.Make<ReflectionTypeServices>(SymbolKind.Assembly, "Services"), emission);
        using var output = new MemoryStream();
        using var debug = new MemoryStream();
        var options = new EmitOptions();
        Assert.Same(services.Emitter, services.Emitter);
        var result = services.Emitter.Emit(output, debug, options);
        Assert.True(result.Success);
        Assert.Same(output, emission.Output);
        Assert.Same(debug, emission.Debug);
        Assert.Same(options, emission.Options);
        Assert.Equal(1, emission.Calls);
        Assert.Equal(0, reads);
        Assert.Null(services.CoreAssembly);
        Assert.True(output.CanWrite);
    }

    private sealed class EmissionServices : DotNetEmissionServices
    {
        public bool UsesStructuralTuples => false;
        public bool UsesSourceObjectRoot => false;
        public bool HasSemanticReferences => false;
        public System.Reflection.AssemblyName? SelectedCoreIdentity => null;
        public Stream? Output { get; private set; }
        public Stream? Debug { get; private set; }
        public EmitOptions? Options { get; private set; }
        public int Calls { get; private set; }

        public void EmitArtifact(Stream output, Stream? debugOutput, EmitOptions? options)
        {
            Output = output;
            Debug = debugOutput;
            Options = options;
            Calls++;
        }
    }
}
