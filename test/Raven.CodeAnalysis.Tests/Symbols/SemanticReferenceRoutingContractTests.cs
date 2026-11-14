using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class SemanticReferenceRoutingContractTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void CompositeSemanticInputReceivesExactCompilationWithoutCliOrValidation()
    {
        var compilation = CompilationIdentity();
        var symbol = AssemblyIdentity("Semantic");
        var reference = new SemanticReference(_ => symbol);
        var cli = new RecordingCli(_ => throw new InvalidOperationException("Unexpected CLI loading"));
        var loader = new CompositeSemanticDataLoader(compilation, cli);
        Assert.Same(symbol, loader.LoadReference(reference));
        Assert.Same(compilation, reference.Compilation);
        Assert.Equal(1, reference.Calls);
        Assert.Equal(0, cli.Calls);
        Assert.Equal(0, reference.Validations);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNetCompositePreservesCliDispatchAndOmittedResults(bool omit)
    {
        var reference = MetadataReference.CreateFromFile("input.dll");
        var symbol = omit ? null : AssemblyIdentity("Cli");
        var cli = new RecordingCli(input =>
        {
            Assert.Same(reference, input);
            return symbol;
        });
        var loader = new CompositeSemanticDataLoader(CompilationIdentity(), cli);
        Assert.Same(symbol, loader.LoadReference(reference));
        Assert.Equal(1, cli.Calls);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrNativeLoaderAcceptsSemanticInputWithoutValidatingAgain()
    {
        var compilation = CompilationIdentity();
        var symbol = AssemblyIdentity("Native");
        var reference = new SemanticReference(_ => symbol);
        var loader = new NativeSemanticDataLoader(compilation);
        Assert.Same(symbol, loader.LoadReference(reference));
        Assert.Same(compilation, reference.Compilation);
        Assert.Equal(0, reference.Validations);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrNativeLoaderRejectsCliInputBeforeOpeningItsPath()
    {
        var missing = MetadataReference.CreateFromFile(Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".dll"));
        var exception = Assert.Throws<TargetInitializationException>(() => new NativeSemanticDataLoader(CompilationIdentity()).LoadReference(missing));
        Assert.Equal("native metadata mode requires semantic references exclusively", exception.Message);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void SemanticFailuresPropagateWithoutFallback(bool native)
    {
        var expected = new InvalidOperationException("provider failure");
        var reference = new SemanticReference(_ => throw expected);
        var cli = new RecordingCli(_ => throw new InvalidOperationException("Unexpected fallback"));
        var compilation = CompilationIdentity();
        ISemanticDataLoader loader = native ? new NativeSemanticDataLoader(compilation) : new CompositeSemanticDataLoader(compilation, cli);
        Assert.Same(expected, Assert.Throws<InvalidOperationException>(() => loader.LoadReference(reference)));
        Assert.Equal(0, cli.Calls);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void EachLoadInvokesProviderInItsOwningCompilation(bool native)
    {
        var reference = new SemanticReference(_ => AssemblyIdentity("Fresh"));
        var firstCompilation = CompilationIdentity();
        var secondCompilation = CompilationIdentity();
        var cli = new RecordingCli(_ => throw new InvalidOperationException("Unexpected CLI loading"));
        ISemanticDataLoader first = native ? new NativeSemanticDataLoader(firstCompilation) : new CompositeSemanticDataLoader(firstCompilation, cli);
        ISemanticDataLoader second = native ? new NativeSemanticDataLoader(secondCompilation) : new CompositeSemanticDataLoader(secondCompilation, cli);
        var firstSymbol = first.LoadReference(reference);
        Assert.Same(firstCompilation, reference.Compilation);
        Assert.NotSame(firstSymbol, first.LoadReference(reference));
        Assert.Same(firstCompilation, reference.Compilation);
        Assert.NotSame(firstSymbol, second.LoadReference(reference));
        Assert.Same(secondCompilation, reference.Compilation);
        Assert.Equal(3, reference.Calls);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void CompilationReferenceEqualityUsesCompilationIdentity()
    {
        var compilation = CompilationIdentity();
        MetadataReference first = new CompilationReference(compilation);
        MetadataReference equal = new CompilationReference(compilation);
        MetadataReference different = new CompilationReference(CompilationIdentity());
        Assert.Same(compilation, ((CompilationReference)first).Compilation);
        Assert.True(first == equal);
        Assert.False(first != equal);
        Assert.True(first.Equals((object)equal));
        Assert.Equal(compilation.GetHashCode(), first.GetHashCode());
        Assert.Equal(first.GetHashCode(), equal.GetHashCode());
        Assert.False(first == different);
        Assert.False(first.Equals((MetadataReference?)null));
        Assert.False(first.Equals(new object()));
        Assert.False(first.Equals(MetadataReference.CreateFromFile("input.dll")));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void LoaderStateAndCompilationReferenceConstructorStayInternal()
    {
        Assert.True(typeof(CompositeSemanticDataLoader).IsSealed);
        Assert.True(typeof(NativeSemanticDataLoader).IsSealed);
        Assert.True(typeof(CompilationReference).IsSealed);
        foreach (var type in new[] { typeof(CompositeSemanticDataLoader), typeof(NativeSemanticDataLoader) })
            Assert.All(type.GetFields(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly), field => Assert.True(field.IsPrivate));
        Assert.Empty(typeof(CompilationReference).GetConstructors());
        Assert.True(Assert.Single(typeof(CompilationReference).GetConstructors(BindingFlags.Instance | BindingFlags.NonPublic)).IsAssembly);
    }

    // These boundary tests only pass Compilation as an identity token. They do
    // not invoke its unfinished Raven APIs or claim compilation setup coverage.
    private static Compilation CompilationIdentity() => (Compilation)RuntimeHelpers.GetUninitializedObject(typeof(Compilation));

    private static AssemblySymbol AssemblyIdentity(string name) => MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, name);

    private sealed class SemanticReference(Func<Compilation, AssemblySymbol> create) : MetadataReference, ISemanticMetadataReference
    {
        public Compilation? Compilation { get; private set; }
        public int Calls { get; private set; }
        public int Validations { get; private set; }

        public string? Validate(Compilation compilation)
        {
            Validations++;
            throw new InvalidOperationException("Validation belongs to target configuration");
        }

        public AssemblySymbol CreateAssemblySymbol(Compilation compilation)
        {
            Compilation = compilation;
            Calls++;
            return create(compilation);
        }

        public override bool Equals(object? obj) => ReferenceEquals(this, obj);
        public override bool Equals(MetadataReference? other) => ReferenceEquals(this, other);
        public override int GetHashCode() => RuntimeHelpers.GetHashCode(this);
    }

    private sealed class RecordingCli(Func<MetadataReference, AssemblySymbol?> load) : ISemanticDataLoader
    {
        public int Calls { get; private set; }

        public AssemblySymbol? LoadReference(MetadataReference reference)
        {
            Calls++;
            return load(reference);
        }
    }
}
