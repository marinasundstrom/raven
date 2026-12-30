using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

public sealed class SpecialTypeLookupTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetPreferredCoreReplacesProvisionalHitOrMiss(bool earlyHit)
    {
        var services = new Services(CompilationOptions.DotNet);
        var early = services.Type("System", SpecialType.System_String);
        var final = services.Type("System.Runtime", SpecialType.System_String);
        var compilation = Create(services, [("System", earlyHit ? early : null), ("System.Runtime", final)],
            owner =>
            {
                var provisional = owner.LookupSpecialType(services, SpecialType.System_String);
                if (earlyHit)
                    Assert.Same(early, provisional);
                else
                {
                    Assert.Equal(TypeKind.Error, provisional.TypeKind);
                    Assert.NotSame(services.MissingSpecialType, provisional);
                    Assert.Null(provisional.ContainingSymbol);
                }
            });

        Assert.Same(final, compilation.LookupSpecialType(services, SpecialType.System_String));
        Assert.Same(final, compilation.LookupPrimitiveMemberProvider(services, SpecialType.System_String));
        Assert.Same(services.UnitTypeSymbol, compilation.LookupSpecialType(services, SpecialType.System_Unit));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(SpecialType.System_Int32)]
    [InlineData(SpecialType.System_String)]
    [InlineData(SpecialType.None)]
    public void NeoClrExplicitPrimitiveRequiresMatchingIdentity(SpecialType provided)
    {
        var imports = new MetadataImportOptions("Core", new Dictionary<SpecialType, string> { [SpecialType.System_Int32] = "Numbers" });
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var selected = services.Type("Numbers", SpecialType.System_Int32);
        Set(selected, "get_SpecialType", provided);
        var compilation = Create(services, [("Core", services.Type("Core", SpecialType.System_Int32)), ("Numbers", selected)]);
        Assert.Same(provided == SpecialType.System_Int32 ? selected : services.MissingSpecialType,
            compilation.LookupSpecialType(services, SpecialType.System_Int32));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrSourcePrimitiveMembersRetainImportedStorage()
    {
        var imports = new MetadataImportOptions("Core", null, [SpecialType.System_Int32]);
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        services.Source = services.Type("Test", SpecialType.System_Int32);
        var storage = services.Type("Core", SpecialType.System_Int32);
        var compilation = Create(services, [("Core", storage)]);
        Assert.Same(storage, compilation.LookupSpecialType(services, SpecialType.System_Int32));
        Assert.Same(services.Source, compilation.LookupPrimitiveMemberProvider(services, SpecialType.System_Int32));
        Assert.Equal("System.Int32", services.SourceName);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(SpecialType.System_Threading_Tasks_Task_T)]
    [InlineData(SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T)]
    [InlineData(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine)]
    public void NeoClrAsyncOwnerUsesItsSourceDeclarations(SpecialType kind)
    {
        var imports = new MetadataImportOptions("Core").WithAsyncAssemblyName("Test");
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        services.Source = services.Type("Test", kind);
        var compilation = Create(services, [("Core", services.Type("Core", kind))]);
        Assert.Same(services.Source, compilation.LookupSpecialType(services, kind));
        Assert.Equal(services.Runtime.GetSpecialTypeMetadataName(kind), services.SourceName);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void NeoClrExternalAsyncProviderMustSupplyTheRequestedType(bool available)
    {
        const SpecialType kind = SpecialType.System_Threading_Tasks_Task_T;
        var imports = new MetadataImportOptions("Core").WithAsyncAssemblyName("Async");
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var selected = available ? services.Type("Async", kind) : null;
        var compilation = Create(services, [("Core", services.Type("Core", kind)), ("Async", selected)]);
        Assert.Same(selected ?? services.MissingSpecialType, compilation.LookupSpecialType(services, kind));
        Assert.Null(services.SourceName);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrSourceCoreOwnsSpecialTypesExceptUnit()
    {
        var imports = new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore();
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        services.Source = services.Type("Test", SpecialType.System_String);
        var compilation = Create(services, [("Core", services.Type("Core", SpecialType.System_String))]);
        Assert.Same(services.Source, compilation.LookupSpecialType(services, SpecialType.System_String));
        Assert.Same(services.UnitTypeSymbol, compilation.LookupSpecialType(services, SpecialType.System_Unit));
        Assert.Equal("System.String", services.SourceName);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void NeoClrMissingSourceOrNativeObjectCannotFallBackToOrdinaryReference(bool source)
    {
        var imports = source ? new MetadataImportOptions("Core", null, null, true)
            : new MetadataImportOptions("Core").WithObjectAssemblyName("Root");
        var services = new Services(CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var compilation = Create(services, [("Root", services.Type("Root", SpecialType.System_Object))]);
        Assert.Same(services.MissingSpecialType, compilation.LookupSpecialType(services, SpecialType.System_Object));
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetNeverRequiresRavenCoreEvenWithCustomImports(bool available)
    {
        var options = CompilationOptions.DotNet.WithMetadataImportOptions(new MetadataImportOptions("Core"));
        VerifyNever(options, "Raven.Core", "Raven.Never", available);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(null, true)]
    [InlineData(null, false)]
    [InlineData("Core", true)]
    [InlineData("Core", false)]
    public void NeoClrNeverRequiresSelectedCore(string? owner, bool available)
    {
        var imports = owner is null ? new MetadataImportOptions() : new MetadataImportOptions(owner);
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(imports);
        VerifyNever(options, owner ?? "System.Runtime", "System.Never", available);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrBridgeNeverUsesProfileCore() =>
        VerifyNever(CompilationOptions.NeoCLR, NeoClrCliProfile.CoreAssemblyName, "System.Never", true);

    private static void VerifyNever(CompilationOptions options, string owner, string name, bool available)
    {
        var services = new Services(options);
        var expected = available ? Named(owner, name) : null;
        var compilation = Create(services, [("Other", Named("Other", name)), (owner, expected)]);
        var actual = compilation.GetSpecialType(SpecialType.Never);
        Assert.Same(expected ?? compilation.ErrorTypeSymbol, actual);
        Assert.Same(actual, compilation.NeverType);
    }

    private static Compilation Create(Services services, (string Name, NamedTypeSymbol? Type)[] providers, Action<Compilation>? beforeSecond = null)
    {
        var setup = new CompilationSetupTests.Services();
        var references = providers.Select(item => MetadataReference.CreateFromFile(item.Name + ".dll")).ToArray();
        var compilation = Compilation.Create("Test", services.Options).AddReferences(references);
        setup.Import = reference =>
        {
            var index = Array.IndexOf(references, reference);
            if (index == 1)
                beforeSecond?.Invoke(compilation);

            var (name, type) = providers[index];
            var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, name);
            Set(assembly, "get_GlobalNamespace", setup.Metadata.GlobalNamespace);
            Set(assembly, "GetTypeByMetadataName", new Func<object?[]?, object?>(args =>
                type?.ToFullyQualifiedMetadataName() == (string)args![0]! ? type : null));
            return assembly;
        };
        compilation.EnsureSetup(setup);
        return compilation;
    }

    private sealed class Services(CompilationOptions options) : SpecialTypeLookupServices
    {
        internal CompilationOptions Options => options;
        internal NamedTypeSymbol? Source { get; set; }
        internal string? SourceName { get; private set; }
        public CliRuntimeContract Runtime { get; } = options.TargetPlatform == TargetPlatform.NeoCLR
            ? new NeoClrCliRuntimeContract(options)
            : new DotNetRuntimeContract(options);
        public NamedTypeSymbol UnitTypeSymbol { get; } = Named("Core", "System.Unit");
        public NamedTypeSymbol MissingSpecialType { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public bool EnsureObjectRootDeclared() => true;

        internal NamedTypeSymbol Type(string owner, SpecialType kind)
        {
            var type = Named(owner, Runtime.GetSpecialTypeMetadataName(kind));
            Set(type, "get_SpecialType", kind);
            Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, owner));
            return type;
        }

        public NamedTypeSymbol? LookupSourceType(string name, bool typesOnly)
        {
            Assert.True(typesOnly);
            SourceName = name;
            return Source;
        }
    }
}
