using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class SourceDeclarationPhaseTests
{
    [Fact]
    public void ConcurrentRootBinderRequestsPublishOneRoot()
    {
        var instrumentation = new PerformanceInstrumentation();
        var tree = SyntaxTree.ParseText("class Sample { }");
        var compilation = Compilation.Create("RootBinding", [tree], [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithPerformanceInstrumentation(instrumentation));
        var model = compilation.GetSemanticModel(tree);
        compilation.EnsureSourceDeclarationsDeclared();
        Assert.False(model.RootBinderCreated);

        System.Threading.Tasks.Parallel.For(0, 8, _ =>
        {
            model.EnsureRootBinderCreated();
            Assert.True(model.RootBinderCreated);
        });

        Assert.Equal(1, instrumentation.Setup.RootBinderCreations);
        Assert.False(compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed);
    }

    [Fact]
    public void NamespaceLookupSuppressionIsNestedIdempotentAndCompilationLocal()
    {
        var compilation = Compilation.Create("Test");
        var other = Compilation.Create("Other");
        Assert.False(compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed);

        using (compilation.SuppressSourceNamespaceLookupDeclarationCompletion())
        {
            var inner = compilation.SuppressSourceNamespaceLookupDeclarationCompletion();
            Assert.True(compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed);
            Assert.False(other.IsSourceNamespaceLookupDeclarationCompletionSuppressed);

            inner.Dispose();
            inner.Dispose();
            Assert.True(compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed);
        }

        Assert.False(compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed);
    }

    [Fact]
    public void CompleteOrdersPassesAcrossModelsAndTakesAFreshSnapshot()
    {
        var instrumentation = new PerformanceInstrumentation();
        var compilation = Compilation.Create("Test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithPerformanceInstrumentation(instrumentation));
        var host = new Host();
        host.OnStep = step =>
        {
            if (step == "types:A")
                compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Complete);
            if (step == "constructors")
                host.Models.Add(new Model(host, "C"));
        };

        compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Complete);
        Assert.True(compilation.SourceDeclarationsDeclared);
        Assert.True(compilation.SourceDeclarationsComplete);
        Assert.Equal(new[]
        {
            "types:A", "types:B", "root", "values:A", "values:B",
            "signatures:A", "signatures:B", "constructors",
            "binders:A", "binders:B", "binders:C", "hierarchy:A", "hierarchy:B", "hierarchy:C"
        }, host.Steps);

        foreach (var phase in Enum.GetValues<SourceDeclarationPhase>())
            compilation.EnsureDeclarationPhase(host, phase);
        Assert.Equal(2, host.Snapshots);
        var counters = instrumentation.Setup.CaptureSnapshot();
#if RAVEN_INSTRUMENTATION
        const long expectedCalls = 1;
#else
        const long expectedCalls = 0;
#endif
        Assert.Equal(expectedCalls, counters.EnsureSourceDeclarationsCompleteCalls);
        Assert.Equal(expectedCalls, counters.EnsureSourceDeclarationsDeclaredCalls);
    }

    [Fact]
    public void TypeLookupStopsBeforeSignaturesAndCompletion()
    {
        var compilation = Compilation.Create("Test");
        var host = new Host();
        compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Types);
        compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Types);
        Assert.Equal(new[] { "types:A", "types:B", "root", "values:A", "values:B" }, host.Steps);
        Assert.False(compilation.SourceDeclarationsDeclared);
        Assert.False(compilation.SourceDeclarationsComplete);

        compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Signatures);
        Assert.True(compilation.SourceDeclarationsDeclared);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.Equal("constructors", host.Steps.Last());
    }

    [Theory]
    [InlineData("types:B", false)]
    [InlineData("signatures:A", false)]
    [InlineData("constructors", false)]
    [InlineData("hierarchy:B", true)]
    public void FailureReleasesOwnershipAndAllowsRetry(string failedStep, bool declared)
    {
        var compilation = Compilation.Create("Test");
        var host = new Host();
        host.OnStep = step =>
        {
            if (step == failedStep)
                throw new InvalidOperationException(step);
        };

        var error = Assert.Throws<InvalidOperationException>(() =>
            compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Complete));
        Assert.Equal(failedStep, error.Message);
        Assert.Equal(declared, compilation.SourceDeclarationsDeclared);
        Assert.False(compilation.SourceDeclarationsComplete);
        host.OnStep = null;
        host.Steps.Clear();
        compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Complete);
        Assert.True(compilation.SourceDeclarationsComplete);
        Assert.Equal(declared ? "binders:A" : "types:A", host.Steps.First());
        Assert.Equal("hierarchy:B", host.Steps.Last());
    }

    [Fact]
    public void ConcurrentCompletionPublishesOneCompletedPass()
    {
        var compilation = Compilation.Create("Test");
        var host = new Host();
        Parallel.For(0, 16, _ =>
        {
            compilation.EnsureDeclarationPhase(host, SourceDeclarationPhase.Complete);
            Assert.True(compilation.SourceDeclarationsComplete);
        });
        Assert.Equal(2, host.Snapshots);
        Assert.Equal(1, host.Steps.Count(step => step == "constructors"));
        Assert.Equal(1, host.Steps.Count(step => step == "hierarchy:B"));
    }

    private sealed class Host : DeclarationPhaseServices
    {
        public Host() => Models = [new Model(this, "A"), new Model(this, "B")];

        public List<SourceDeclarationModel> Models { get; }
        public List<string> Steps { get; } = [];
        public Action<string>? OnStep { get; set; }
        public int Snapshots { get; private set; }

        public void EnsureSetup() { }

        public IEnumerable<SourceDeclarationModel> GetDeclarationModels()
        {
            Snapshots++;
            return Models.ToArray();
        }

        public void SelectSourceObjectRoot() => Record("root");

        public void EnsureDefaultConstructorsDeclared() => Record("constructors");

        public void Record(string step)
        {
            Steps.Add(step);
            OnStep?.Invoke(step);
        }
    }

    private sealed class Model(Host host, string name) : SourceDeclarationModel
    {
        public void EnsureDeclarations() => host.Record("types:" + name);
        public void EnsureSourceCoreNamespaceValuesDeclared() => host.Record("values:" + name);
        public void EnsureMemberSignaturesDeclared() => host.Record("signatures:" + name);
        public void EnsureCompilationUnitDeclarationBindersCreated() => host.Record("binders:" + name);
        public void CompleteSealedHierarchyDeclarations() => host.Record("hierarchy:" + name);
    }
}
