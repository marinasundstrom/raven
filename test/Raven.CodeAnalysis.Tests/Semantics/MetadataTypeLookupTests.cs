using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

public sealed class MetadataTypeLookupTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ReentrantLookupDoesNotHideLaterSourceType(bool earlyMacro)
    {
        var compilation = Compilation.Create("Test");
        if (earlyMacro)
            compilation = compilation.AddMacroSyntaxTrees(SyntaxTree.ParseText("macro Sample() {}"));
        compilation.EnsureSetup(new CompilationSetupTests.Services());
        var source = Named("Test", "N.Type");
        var macro = earlyMacro ? Named("Macros", "N.Type") : null;
        var services = new Services(compilation.Options) { Source = source, Macro = macro, IsDeclaringSourceTypes = true };
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "N");
        Set(ns, "get_IsGlobalNamespace", false);
        Set(ns, "ToMetadataName", "N");

        Assert.Same(macro, compilation.LookupMetadataType(services, ns, "Type"));
        Assert.Empty(services.SourceRequests);
        services.IsDeclaringSourceTypes = false;
        Assert.Same(source, compilation.LookupMetadataType(services, ns, "Type"));
        Assert.Same(source, compilation.LookupMetadataType(services, "N.Type"));
        Assert.Equal(("N.Type", false), Assert.Single(services.SourceRequests));
    }

    [Fact, Trait("Target", "Shared")]
    public void ScopedFallbackAndMissAreCachedSeparately()
    {
        var compilation = Compilation.Create("Test");
        compilation.EnsureSetup(new CompilationSetupTests.Services());
        var services = new Services(compilation.Options) { Source = Named("Test", "Other"), SourceName = "Other" };
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "N");
        Set(ns, "get_IsGlobalNamespace", false);
        Set(ns, "ToMetadataName", "N");
        for (var i = 0; i < 2; i++)
        {
            Assert.Same(services.Source, compilation.LookupMetadataType(services, ns, "Other"));
            Assert.Null(compilation.LookupMetadataType(services, ns, "Missing"));
        }

        Assert.Equal(["N.Other", "Other", "N.Missing", "Missing"], services.SourceRequests.Select(item => item.Name));
    }

    [Fact, Trait("Target", "Shared")]
    public void ImportQueryNeverStartsSourceDeclarations()
    {
        var compilation = Compilation.Create("Test").AddReferences(MetadataReference.CreateFromFile("example.dll"));
        var services = new Services(compilation.Options) { Source = Named("Test", "N.Type") };
        var setup = new CompilationSetupTests.Services();
        setup.Import = _ =>
        {
            Assert.Null(compilation.LookupMetadataType(services, "N.Type"));
            Assert.Empty(services.SourceRequests);
            return setup.Metadata;
        };
        compilation.EnsureSetup(setup);
        Assert.Same(services.Source, compilation.LookupMetadataType(services, "N.Type"));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrSourceCoreQueriesUseTypeDeclarationsWithoutCompletingSignatures()
    {
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(
            new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore());
        var compilation = Compilation.Create("Core", options);
        compilation.EnsureSetup(new CompilationSetupTests.Services());
        var services = new Services(options) { Source = Named("Core", "System.Object"), SourceName = "System.Object" };
        Assert.Same(services.Source, compilation.LookupMetadataType(services, "System.Object"));
        Assert.Same(services.Source, compilation.LookupMetadataType(services, "System.Object", "Core"));
        Assert.Null(compilation.LookupMetadataType(services, "System.Object", "Different"));
        Assert.Equal(2, services.SourceRequests.Count);
        Assert.All(services.SourceRequests, request => Assert.True(request.TypesOnly));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(SpecialType.System_Object, "System.Object")]
    [InlineData(SpecialType.System_Int32, "System.Int32")]
    [InlineData(SpecialType.System_Threading_Tasks_Task_T, "System.Concurrency.Tasks.Task`1")]
    [InlineData(SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T, "System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1")]
    [InlineData(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine, "System.Runtime.CompilerServices.AsyncStateMachine")]
    public void NeoClrSelectedOwnersOverrideOrdinaryLookupAndDoNotLeakErrorTypes(SpecialType kind, string name)
    {
        var imports = new MetadataImportOptions("Core", new Dictionary<SpecialType, string>
        {
            [SpecialType.System_Int32] = "Numbers"
        }).WithObjectAssemblyName("Root").WithAsyncAssemblyName("Tasks");
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(imports);
        var compilation = Compilation.Create("Test", options);
        compilation.EnsureSetup(new CompilationSetupTests.Services());
        var services = new Services(options) { Selected = Named("Provider", name) };
        Assert.Same(services.Selected, compilation.LookupMetadataType(services, name));
        Assert.Equal(kind, services.Requested);
        services.Selected = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Assert.Null(compilation.LookupMetadataType(services, name));
        Assert.Empty(services.SourceRequests);
    }

    private sealed class Services(CompilationOptions options) : MetadataTypeLookupServices
    {
        public CliRuntimeContract Runtime { get; } = options.TargetPlatform == TargetPlatform.NeoCLR
            ? new NeoClrCliRuntimeContract(options)
            : new DotNetRuntimeContract(options);
        public bool IsDeclaringSourceTypes { get; set; }
        internal NamedTypeSymbol? Source { get; init; }
        internal string SourceName { get; init; } = "N.Type";
        internal NamedTypeSymbol? Macro { get; init; }
        internal NamedTypeSymbol? Selected { get; set; }
        internal SpecialType Requested { get; private set; }
        internal List<(string Name, bool TypesOnly)> SourceRequests { get; } = [];

        public NamedTypeSymbol? LookupSourceType(string name, bool typesOnly)
        {
            SourceRequests.Add((name, typesOnly));
            return name == SourceName ? Source : null;
        }

        public NamedTypeSymbol? LookupMacroType(string name) => name == "N.Type" ? Macro : null;

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            Requested = specialType;
            return Selected ?? throw new InvalidOperationException();
        }
    }
}
