using System;
using System.IO;
using System.Linq;
using System.Threading;

using Xunit;

namespace Raven.CodeAnalysis.Tests.SourceGeneration;

public sealed class GeneratorDriverContractTests
{
    [Fact]
    public void GeneratedSourcesAreOrderedWithinEachGeneratorAndSnapshotsAreIndependent()
    {
        var input = Compilation.Create("generator-test");
        var first = new Generator(context =>
        {
            context.AddSource("z", "class Last {}");
            context.AddSource(@"folder\a.RVN", "class First {}");
        });
        var second = new Generator(context => context.AddSource("b", "class Second {}"));
        var driver = GeneratorDriver.Create([first, second], "custom");
        var updated = driver.RunGeneratorsAndUpdateCompilation(input, out var output, out var diagnostics);

        Assert.Empty(diagnostics);
        Assert.Empty(input.SyntaxTrees);
        Assert.Empty(driver.GetRunResult().GeneratedSources);
        var run = updated.GetRunResult();
        Assert.Equal(2, run.Results.Length);
        Assert.Equal(new[] { "folder/a.RVN", "z.rvn", "b.rvn" }, run.GeneratedSources.Select(source => source.HintName));
        Assert.Equal(run.GeneratedSources.Select(source => source.SyntaxTree), output.SyntaxTrees);
        Assert.All(run.GeneratedSources, source =>
            Assert.Equal(Path.Combine("custom", typeof(Generator).FullName!, source.HintName), source.SyntaxTree.FilePath));
    }

    [Fact]
    public void DuplicateNormalizedHintRetainsEarlierSourceAndReportsFailure()
    {
        var generator = new Generator(context =>
        {
            context.AddSource("part/a", "class First {}");
            context.AddSource(@"PART\A.rvn", "class Duplicate {}");
        });
        var driver = GeneratorDriver.Create(generator).RunGeneratorsAndUpdateCompilation(
            Compilation.Create("generator-test"), out var output, out var diagnostics);

        Assert.Equal("RVNGEN001", Assert.Single(diagnostics).Id);
        Assert.IsType<ArgumentException>(Assert.Single(driver.GetRunResult().Results).Exception);
        Assert.Equal("class First {}", Assert.Single(output.SyntaxTrees).GetText()!.ToString());
    }

    [Fact]
    public void RequestedCancellationPropagatesFromGenerator()
    {
        using var cancellation = new CancellationTokenSource();
        var driver = GeneratorDriver.Create(new Generator(context =>
        {
            cancellation.Cancel();
            context.CancellationToken.ThrowIfCancellationRequested();
        }));

        var error = Assert.Throws<OperationCanceledException>(() => driver.RunGeneratorsAndUpdateCompilation(
            Compilation.Create("generator-test"), out _, out _, cancellation.Token));
        Assert.Equal(cancellation.Token, error.CancellationToken);
    }

    [Fact]
    public void UnrequestedCancellationIsAGeneratorFailure()
    {
        var error = new OperationCanceledException();
        var driver = GeneratorDriver.Create(new Generator(_ => throw error)).RunGeneratorsAndUpdateCompilation(
            Compilation.Create("generator-test"), out _, out var diagnostics);
        Assert.Equal("RVNGEN001", Assert.Single(diagnostics).Id);
        Assert.Same(error, Assert.Single(driver.GetRunResult().Results).Exception);
    }

    private sealed class Generator(Action<GeneratorExecutionContext> execute) : ISourceGenerator
    {
        public void Initialize(GeneratorInitializationContext context) { }

        public void Execute(GeneratorExecutionContext context) => execute(context);
    }
}
