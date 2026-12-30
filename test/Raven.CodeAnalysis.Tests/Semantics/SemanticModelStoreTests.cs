using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class SemanticModelStoreTests
{
    [Fact]
    public void DeclarationSnapshotFollowsCompilationOrderAfterReverseLookup()
    {
        var trees = Enumerable.Range(0, 12).Select(i => SyntaxTree.ParseText($"class C{i} {{}}")).ToArray();
        var store = new SemanticModelStore<SyntaxTree>([.. trees, trees[0]], tree => tree);
        foreach (var tree in trees.Reverse())
            Assert.Same(tree, store.GetOrCreate(tree));

        store.EnsureCreated(new PerformanceInstrumentation().Setup);
        Assert.Equal(trees, store.SourceModels);
        Assert.Same(store.SourceModels, store.SourceModels);
    }

    [Fact]
    public void SourceAndGeneratedModelsHaveSeparateOwnership()
    {
        var source = SyntaxTree.ParseText("class C {}");
        var generated = SyntaxTree.ParseText("class C {}");
        var store = new SemanticModelStore<object>([source], _ => new object());
        Assert.Null(store.GetExisting(source));
        Assert.Null(store.GetOrCreate(generated));
        Assert.Null(store.CreateTransient(generated));
        var model = store.GetOrCreate(source);
        Assert.NotNull(model);
        Assert.NotSame(model, store.CreateTransient(source));
        store.RegisterGenerated(source, new object());
        Assert.Same(model, store.GetExisting(source));
        var snapshot = store.GeneratedModels;
        store.RegisterGenerated(generated, model);
        var replacement = new object();
        store.RegisterGenerated(generated, replacement);
        Assert.Empty(snapshot);
        Assert.Same(replacement, store.GetOrCreate(generated));
        Assert.Same(replacement, store.CreateTransient(generated));
        Assert.Null(store.GetSource(generated));
        Assert.Same(model, Assert.Single(store.SourceModels));
        Assert.Same(replacement, Assert.Single(store.GeneratedModels));
    }

    [Fact]
    public void BulkCreationOnlyPublishesMissingTreesAndKeepsEarlierSnapshotsStable()
    {
        var first = SyntaxTree.ParseText("class A {}");
        var second = SyntaxTree.ParseText("class B {}");
        var setup = new PerformanceInstrumentation().Setup;
        var store = new SemanticModelStore<object>([first, second, first], tree => tree);
        Assert.Same(first, store.GetOrCreate(first));
        var before = store.SourceModels;
        store.EnsureCreated(setup);
        store.EnsureCreated(setup);
        Assert.Same(first, Assert.Single(before));
        Assert.Equal(2, store.SourceModels.Count);
        Assert.Same(second, store.GetSource(second));
#if RAVEN_INSTRUMENTATION
        Assert.Equal(1, setup.SemanticModelsCreated);
        Assert.Equal(2, setup.EnsureSemanticModelsCreatedCalls);
#else
        Assert.Equal(0, setup.SemanticModelsCreated);
        Assert.Equal(0, setup.EnsureSemanticModelsCreatedCalls);
#endif
    }

    [Fact]
    public void ParallelQueriesAndSetupOnlyConstructOneModelPerTree()
    {
        var tree = SyntaxTree.ParseText("class C {}");
        var setup = new PerformanceInstrumentation().Setup;
        var calls = 0;
        var store = new SemanticModelStore<object>([tree], _ =>
        {
            Interlocked.Increment(ref calls);
            return new object();
        });
        var results = new object?[128];
        Parallel.For(0, results.Length, index =>
        {
            if (index % 2 == 0)
                store.EnsureCreated(setup);
            results[index] = store.GetOrCreate(tree);
        });
        Assert.Equal(1, calls);
        var model = Assert.Single(store.SourceModels);
        Assert.All(results, result => Assert.Same(model, result));
    }

    [Fact]
    public void RecursiveSetupAndFailedCreationLeaveTheRemainingTreesRetryable()
    {
        var first = SyntaxTree.ParseText("class A {}");
        var second = SyntaxTree.ParseText("class B {}");
        var setup = new PerformanceInstrumentation().Setup;
        var calls = new List<SyntaxTree>();
        SemanticModelStore<object>? store = null;
        store = new SemanticModelStore<object>([first, second], tree =>
        {
            calls.Add(tree);
            store!.EnsureCreated(setup);
            if (calls.Count == 2)
                throw new InvalidOperationException();
            return tree;
        });
        Assert.Throws<InvalidOperationException>(() => store.EnsureCreated(setup));
        Assert.Same(first, store.GetExisting(first));
        Assert.Null(store.GetExisting(second));
        store.EnsureCreated(setup);
        Assert.Equal(new[] { first, second, second }, calls);
        Assert.Same(second, store.GetExisting(second));
    }

    [Fact]
    public void ProjectionPrefersMatchingPathThenFallsBackToExactText()
    {
        const string text = "class C {}";
        var first = SyntaxTree.ParseText(text, path: "other.rvn");
        var second = SyntaxTree.ParseText(text, path: "target.rvn");
        var store = new SemanticModelStore<object>([first, second], tree => tree);
        Assert.Same(second, store.FindProjection(SyntaxTree.ParseText(text, path: "TARGET.rvn"), 0, []));
        Assert.Same(first, store.FindProjection(SyntaxTree.ParseText(text, path: "missing.rvn"), 0, []));
        Assert.Null(store.FindProjection(SyntaxTree.ParseText("class c {}", path: "target.rvn"), 0, []));
    }

    [Fact]
    public void AuthoredPositionSelectsTheLocalMacroOrConsumerProjection()
    {
        const string text = """
            macro Decorate(on target: Raven.CodeAnalysis.Syntax.ClassDeclarationSyntax) {
                replace target
            }
            class C {}
            """;
        var tree = SyntaxTree.ParseText(text, path: "mixed.rvn");
        var compilation = Compilation.Create("Test").AddSyntaxTreesWithLocalMacros(tree);
        var store = new SemanticModelStore<object>(compilation.SyntaxTrees, source => source);
        Assert.Same(Assert.Single(compilation.MacroSyntaxTrees),
            store.FindProjection(tree, text.IndexOf("replace", StringComparison.Ordinal), compilation.MacroSyntaxTrees));
        Assert.Same(Assert.Single(compilation.SyntaxTrees),
            store.FindProjection(tree, text.IndexOf("class C", StringComparison.Ordinal), compilation.MacroSyntaxTrees));
    }
}
