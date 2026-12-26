using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompilationSetupTests
{
    [Fact]
    public void FirstSourceModuleQueryPublishesOneAssemblyAndNamespace()
    {
        var compilation = Compilation.Create("Test");
        var services = new Services();
        var module = compilation.GetSourceModule(services);
        Assert.Same(module, compilation.GetSourceModule(services));
        Assert.Same(module, Assert.Single(module.ContainingAssembly.Modules));
        Assert.Same(compilation.SourceGlobalNamespace, module.GlobalNamespace);
        Assert.Equal(1, services.Starts);
        Assert.True(compilation.IsSetupComplete);
    }

    [Fact]
    public void ConcurrentReadersShareOneCompletedSetupAndNamespace()
    {
        var tree = SyntaxTree.ParseText("class C {}");
        var compilation = Compilation.Create("Test", [tree]);
        var services = new Services();
        var roots = new NamespaceSymbol[32];
        Parallel.For(0, roots.Length, index =>
        {
            roots[index] = compilation.GetGlobalNamespace(services);
            Assert.True(compilation.IsSetupComplete);
        });

        Assert.All(roots, root => Assert.Same(roots[0], root));
        Assert.Equal(1, services.Starts);
        Assert.Equal(1, services.Programs);
        var module = compilation.GetSourceModule(services);
        Assert.Same(module, Assert.Single(module.ContainingAssembly.Modules));
        Assert.Same(tree, Assert.Single(module.ContainingAssembly.DeclaringSyntaxReferences).SyntaxTree);
        Assert.Same(compilation.SourceGlobalNamespace, Assert.Single(Assert.IsType<MergedNamespaceSymbol>(roots[0]).GetMergedNamespaces()));
    }

    [Theory]
    [InlineData(nameof(Compilation.ErrorSymbol))]
    [InlineData(nameof(Compilation.ErrorTypeSymbol))]
    [InlineData(nameof(Compilation.NullTypeSymbol))]
    [InlineData(nameof(Compilation.UnitTypeSymbol))]
    public void RetryDiscardsSymbolsFromFailedSetup(string property)
    {
        var compilation = Compilation.Create("Test");
        Symbol ReadSymbol() => property switch
        {
            nameof(Compilation.ErrorSymbol) => compilation.ErrorSymbol,
            nameof(Compilation.ErrorTypeSymbol) => compilation.ErrorTypeSymbol,
            nameof(Compilation.NullTypeSymbol) => compilation.NullTypeSymbol,
            nameof(Compilation.UnitTypeSymbol) => compilation.UnitTypeSymbol,
            _ => throw new ArgumentOutOfRangeException(nameof(property))
        };

        Symbol? failed = null;
        var services = new Services { FailFirst = true, BeforeFailure = () => failed = ReadSymbol() };
        Assert.Throws<InvalidOperationException>(() => compilation.EnsureSetup(services));
        Assert.NotNull(failed);

        compilation.EnsureSetup(services);
        var current = ReadSymbol();
        Assert.NotSame(failed, current);
        Assert.Same(current, ReadSymbol());
        Assert.NotSame(failed.ContainingSymbol, current.ContainingSymbol);
    }

    [Fact]
    public void FailedSetupCanRetryWithoutPublishingTheFailedNamespace()
    {
        var compilation = Compilation.Create("Test");
        var services = new Services { FailFirst = true };
        Assert.Throws<InvalidOperationException>(() => compilation.EnsureSetup(services));
        Assert.False(compilation.IsSetupComplete);
        var failed = services.DuringSetup;
        var completed = compilation.GetGlobalNamespace(services);
        Assert.True(compilation.IsSetupComplete);
        Assert.NotSame(failed, completed);
        Assert.Same(services.DuringSetup, completed);
        Assert.Equal(2, services.Starts);
        Assert.Equal(2, services.Programs);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RetryImportsReferencesIntoTheNewSession(bool failDuringImport)
    {
        var reference = MetadataReference.CreateFromFile("example.dll");
        var other = MetadataReference.CreateFromFile("other.dll");
        var compilation = Compilation.Create("Consumer").AddReferences(reference, other);
        var first = new Services { FailFirst = !failDuringImport };
        if (failDuringImport)
            first.Import = item => item == other ? throw new InvalidOperationException("import") : first.Metadata;

        Assert.Throws<InvalidOperationException>(() => compilation.EnsureSetup(first));
        Assert.False(compilation.IsSetupComplete);
        Assert.Throws<InvalidOperationException>(() => compilation.SourceGlobalNamespace);
        var next = new Services();
        next.Import = item =>
        {
            if (item == other)
            {
                var provisional = Assert.IsType<MergedNamespaceSymbol>(compilation.GetGlobalNamespace(next));
                Assert.Same(next.Metadata.GlobalNamespace, Assert.Single(provisional.GetMergedNamespaces()));
            }
            return next.Metadata;
        };
        Assert.Same(next.Metadata, compilation.GetAssemblyOrModuleSymbol(next, reference));
        Assert.Equal(2, next.Loads);
        Assert.DoesNotContain(first.Metadata, compilation.GetSourceModule(next).ReferencedAssemblySymbols);
    }

    [Fact]
    public void FirstReferenceQueryUsesProviderOnceAndIncludesSourceReferences()
    {
        var source = Compilation.Create("Source");
        var reference = source.ToMetadataReference();
        var metadata = MetadataReference.CreateFromFile("example.dll");
        var compilation = Compilation.Create("Consumer").AddReferences(reference, metadata);
        var services = new Services();
        var assembly = compilation.GetAssemblyOrModuleSymbol(services, metadata);
        Assert.Same(services.Metadata, assembly);
        Assert.Same(assembly, compilation.GetAssemblyOrModuleSymbol(services, metadata));
        var sourceAssembly = source.GetSourceModule(services).ContainingAssembly;
        Assert.Same(sourceAssembly, compilation.GetAssemblyOrModuleSymbol(services, reference));
        Assert.True(source.IsSetupComplete);
        Assert.Equal(1, services.Loads);
        Assert.Equal(1, services.SourceInitializations);
        var references = compilation.GetSourceModule(services).ReferencedAssemblySymbols;
        Assert.Equal(2, references.Length);
        Assert.Contains(sourceAssembly, references);
        Assert.Contains(assembly, references);
    }

    internal sealed class Services : CompilationSetupServices, ISemanticDataLoader
    {
        private readonly SourceContainerServices _containers = Make<SourceContainerServices>(SymbolKind.Namespace, "Services");
        internal readonly SourceAssemblySymbol Metadata;
        internal Func<MetadataReference, AssemblySymbol>? Import { get; set; }
        internal int Starts, Programs, Loads, SourceInitializations;
        internal bool FailFirst { get; init; }
        internal Action? BeforeFailure { get; init; }
        internal NamespaceSymbol? DuringSetup { get; private set; }

        internal Services()
        {
            Metadata = new SourceAssemblySymbol(_containers, "Imported", []);
            _ = new SourceModuleSymbol("Imported", Metadata, [], [], []);
        }

        public ISemanticDataLoader BeginSetup(Compilation compilation)
        {
            Interlocked.Increment(ref Starts);
            return this;
        }

        public AssemblySymbol? LoadReference(MetadataReference reference)
        {
            Loads++;
            return Import?.Invoke(reference) ?? Metadata;
        }

        public SourceContainerServices InitializeBinders(Compilation compilation) => _containers;

        public void EnsureSourceTypesInitialized(Compilation compilation)
        {
            Assert.True(compilation.IsSetupComplete);
            SourceInitializations++;
        }

        public void InitializePrograms(Compilation compilation, MacroRegistry registry)
        {
            Programs++;
            DuringSetup = compilation.GetGlobalNamespace(this);
            Assert.False(compilation.IsSetupComplete);
            if (FailFirst && Programs == 1)
            {
                BeforeFailure?.Invoke();
                throw new InvalidOperationException("setup");
            }
        }

        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree) => [];
        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree) => throw new NotSupportedException();
        public EmitResult Emit(Compilation compilation, Stream image) => throw new NotSupportedException();
    }
}
