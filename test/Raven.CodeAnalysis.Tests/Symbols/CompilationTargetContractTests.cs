using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class CompilationTargetContractTests
{
    private static MetadataReference CoreReference => MetadataReference.CreateFromFile(typeof(object).Assembly.Location);

    private static CompilationOptions NativeOptions => CompilationOptions.NeoCLR.WithMetadataImportOptions(
        new MetadataImportOptions(NeoClrCliProfile.CoreAssemblyName).WithNativeMetadata());

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(nameof(CompilationTarget.CoreAssembly))]
    [InlineData(nameof(CompilationTarget.RuntimeCoreAssembly))]
    [InlineData(nameof(CompilationTarget.EmitCoreAssembly))]
    public void DotNetReflectionCoreQueriesRequestSetupBeforeReading(string query)
    {
        var services = new Services(new CompilationOptions(), [CoreReference]);
        var target = new CompilationTarget(services);
        var initialized = false;
        services.OnSetup = () =>
        {
            target.BeginSetup();
            target.InitializeSemanticData();
            initialized = true;
        };

        var assembly = query switch
        {
            nameof(CompilationTarget.CoreAssembly) => target.CoreAssembly,
            nameof(CompilationTarget.RuntimeCoreAssembly) => target.RuntimeCoreAssembly,
            _ => target.EmitCoreAssembly
        };

        Assert.True(initialized);
        Assert.NotNull(assembly);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrNativeReflectionCoreIsRejectedBeforeSetup()
    {
        var services = new Services(NativeOptions, []) { OnSetup = () => throw new Exception("Unexpected setup") };
        var target = new CompilationTarget(services);
        Assert.Throws<InvalidOperationException>(() => target.CoreAssembly);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void TargetSelectionPreservesPolicyAndLazyConstruction(bool neoClr)
    {
        var reads = 0;
        IEnumerable<MetadataReference> References()
        {
            reads++;
            yield return CoreReference;
        }
        var services = new Services(neoClr ? CompilationOptions.NeoCLR : new CompilationOptions(), References());
        var target = new CompilationTarget(services);
        Assert.Equal(neoClr, target.RuntimeContract is NeoClrCliRuntimeContract);
        Assert.Equal(!neoClr, target.RuntimeContract is DotNetRuntimeContract);
        Assert.Same(target.Emitter, target.Emitter);
        Assert.Same(target.ReflectionTypeLoader, target.ReflectionTypeLoader);
        Assert.Equal(1, services.EmissionCreations);
        Assert.Equal(0, reads);
        target.BeginSetup();
        Assert.Same(typeof(object).Assembly, target.RuntimeCoreAssembly);
        Assert.Same(target.RuntimeCoreAssembly, target.EmitCoreAssembly);
        Assert.Equal(0, reads);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetLoadsCliAndSemanticReferencesWithOriginalCompilationIdentity()
    {
        var reference = new SemanticReference(null);
        var services = new Services(new CompilationOptions().WithMetadataImportOptions(new MetadataImportOptions()), [CoreReference, reference]);
        var target = new CompilationTarget(services);
        target.BeginSetup();
        var loader = target.InitializeSemanticData();
        Assert.IsType<CompositeSemanticDataLoader>(loader);
        Assert.NotNull(loader.LoadReference(CoreReference));
        Assert.Same(reference.Symbol, loader.LoadReference(reference));
        Assert.Same(services.Owner, reference.Owner);
        Assert.NotSame(target.CoreAssembly, target.RuntimeCoreAssembly);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrNativeLoadingDoesNotRequireCliReferencesOrReflectionCore()
    {
        var reference = new SemanticReference(null);
        var services = new Services(NativeOptions, [reference]);
        var target = new CompilationTarget(services);
        target.BeginSetup();
        Assert.Null(target.GetConfigurationDiagnostic());
        var loader = target.InitializeSemanticData();
        Assert.IsType<NativeSemanticDataLoader>(loader);
        Assert.Same(reference.Symbol, loader.LoadReference(reference));
        Assert.Same(services.Owner, reference.Owner);
        Assert.Throws<InvalidOperationException>(() => target.CoreAssembly);
        Assert.Same(typeof(object).Assembly, target.RuntimeCoreAssembly);
        Assert.Same(target.RuntimeCoreAssembly, target.EmitCoreAssembly);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NativeWorkspaceSourceReferenceRequiresNativeMetadataAndTheSameCore()
    {
        CompilationTarget WithSource(CompilationOptions options) => new(new Services(NativeOptions,
            [Compilation.Create("Library", options).ToMetadataReference()]));

        Assert.IsType<NativeSemanticDataLoader>(WithSource(NativeOptions).InitializeSemanticData());
        Assert.Throws<TargetInitializationException>(() => WithSource(new CompilationOptions()).InitializeSemanticData());
        Assert.Throws<TargetInitializationException>(() => WithSource(CompilationOptions.NeoCLR).InitializeSemanticData());
        var otherCore = NativeOptions.WithMetadataImportOptions(new MetadataImportOptions("Other").WithNativeMetadata());
        Assert.Throws<TargetInitializationException>(() => WithSource(otherCore).InitializeSemanticData());
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void NativeSelectionRejectsWrongTargetOrCliReferencesBeforeFileAccess(bool neoClr)
    {
        var options = NativeOptions.WithTargetPlatform(neoClr ? TargetPlatform.NeoCLR : TargetPlatform.DotNet);
        MetadataReference[] references = neoClr ? [MetadataReference.CreateFromFile("missing-native-input.dll")] : [];
        var target = new CompilationTarget(new Services(options, references));
        var error = Assert.Throws<TargetInitializationException>(() => target.InitializeSemanticData());
        Assert.Contains("NeoCLR target and semantic references exclusively", error.Message);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void PlatformAndConfigurationErrorsPrecedeProviderValidation(bool unsupported)
    {
        var reference = new SemanticReference("provider error");
        var options = unsupported ? new CompilationOptions().WithTargetPlatform((TargetPlatform)99)
            : new CompilationOptions().WithMetadataImportOptions(new MetadataImportOptions().WithNativeMetadata());
        var target = new CompilationTarget(new Services(options, [reference]));
        var diagnostic = target.GetConfigurationDiagnostic();
        Assert.NotNull(diagnostic);
        Assert.Equal(unsupported ? "RAVT005" : "RAVT003", diagnostic.Id);
        Assert.Equal(0, reference.Validations);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ProviderValidationStopsAtFirstErrorAndPreservesOwner()
    {
        var valid = new SemanticReference(null);
        var first = new SemanticReference("first failure");
        var later = new SemanticReference("later failure");
        var services = new Services(new CompilationOptions(), [valid, CoreReference, first, later]);
        var target = new CompilationTarget(services);
        Assert.Contains("first failure", target.GetConfigurationDiagnostic()!.GetMessage());
        Assert.Equal(1, valid.Validations);
        Assert.Equal(1, first.Validations);
        Assert.Equal(0, later.Validations);
        Assert.Same(services.Owner, first.Owner);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetResolvedValidationUsesRuntimeServicesAfterMetadataSelection()
    {
        var services = new Services(new CompilationOptions().WithMetadataImportOptions(new MetadataImportOptions()), [CoreReference]);
        Set(services.RuntimeServices, "GetSourceObjectRootError", "runtime service error");
        var target = new CompilationTarget(services);
        target.BeginSetup();
        target.InitializeSemanticData();
        Assert.Contains("runtime service error", target.GetResolvedConfigurationDiagnostic()!.GetMessage());
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrResolvedValidationUsesNativeIdentityWithoutReflectionCore()
    {
        var services = new Services(NativeOptions, []);
        Set(services.RuntimeServices, "get_ReferencedAssemblySymbols", Array.Empty<AssemblySymbol>());
        var target = new CompilationTarget(services);
        Assert.Contains("exactly one native semantic core", target.GetResolvedConfigurationDiagnostic()!.GetMessage());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetReuseSharesMetadataButCreatesIndependentProjectorsAndSymbols()
    {
        var options = new CompilationOptions().WithMetadataImportOptions(new MetadataImportOptions());
        var first = new CompilationTarget(new Services(options, [CoreReference]));
        first.BeginSetup();
        var firstLoader = first.InitializeSemanticData();
        var second = new CompilationTarget(new Services(options, [CoreReference]));
        second.AdoptMetadataReuseFrom(first);
        second.BeginSetup();
        var secondLoader = second.InitializeSemanticData();
        Assert.Same(first.CoreAssembly, second.CoreAssembly);
        Assert.NotSame(first.HostRuntime, second.HostRuntime);
        Assert.NotSame(first.ReflectionTypeLoader, second.ReflectionTypeLoader);
        Assert.NotSame(firstLoader.LoadReference(CoreReference), secondLoader.LoadReference(CoreReference));
    }

    private sealed class Services(CompilationOptions options, IEnumerable<MetadataReference> references) : CompilationTargetServices
    {
        public Compilation Owner { get; } = Compilation.Create("TargetOwner", options);
        public CompilationOptions Options => options;
        public IEnumerable<MetadataReference> References => references;
        public ReflectionTypeServices ReflectionServices { get; } = Make<ReflectionTypeServices>(SymbolKind.Assembly, "Reflection");
        public RuntimeContractServices RuntimeServices { get; } = Make<RuntimeContractServices>(SymbolKind.Assembly, "Runtime");
        internal Action? OnSetup { get; set; }
        public void EnsureSetup() => OnSetup?.Invoke();
        public int EmissionCreations { get; private set; }

        public DotNetEmissionServices CreateEmissionServices()
        {
            EmissionCreations++;
            return Make<DotNetEmissionServices>(SymbolKind.Assembly, "Emission");
        }
    }

    private sealed class SemanticReference(string? error) : MetadataReference, ISemanticMetadataReference
    {
        public AssemblySymbol Symbol { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Semantic");
        public Compilation? Owner { get; private set; }
        public int Validations { get; private set; }

        public string? Validate(Compilation compilation)
        {
            Owner = compilation;
            Validations++;
            return error;
        }

        public AssemblySymbol CreateAssemblySymbol(Compilation compilation)
        {
            Owner = compilation;
            return Symbol;
        }

        public override bool Equals(object? obj) => ReferenceEquals(this, obj);
        public override bool Equals(MetadataReference? other) => ReferenceEquals(this, other);
        public override int GetHashCode() => RuntimeHelpers.GetHashCode(this);
    }
}
