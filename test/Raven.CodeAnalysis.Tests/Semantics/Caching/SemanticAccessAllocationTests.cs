using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

public sealed class SemanticAccessAllocationTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public async Task CompletedAccessScopesDoNotAccumulateAmbientEntries(bool separateCompilations)
    {
        Task measurement;
        using (ExecutionContext.SuppressFlow())
            measurement = Task.Run(() => AssertBoundedAllocations(separateCompilations));
        await measurement;
    }

    private static void AssertBoundedAllocations(bool separateCompilations)
    {
        var trees = Enumerable.Range(0, 256).Select(_ => SyntaxTree.ParseText("")).ToArray();
        var sharedCompilation = Compilation.Create("ambient-depth", trees);
        var models = trees.Select(tree =>
            (separateCompilations ? Compilation.Create("ambient-depth", [tree]) : sharedCompilation)
            .GetSemanticModel(tree)).ToArray();
        var first = models[0];

        // Warm both the lease code and allocation counter before measuring.
        Measure(first);
        var before = Measure(first);
        foreach (var model in models)
        {
            using var access = model.EnterSemanticAccess(default);
        }
        var after = Measure(first);

        // Permit substantial runtime variation, but not allocation proportional
        // to the number of already-completed document/compilation scopes.
        Assert.True(after <= before * 4 + 65_536,
            $"100 access scopes allocated {before} bytes before visiting models and {after} afterward.");
    }

    private static long Measure(SemanticModel model)
    {
        var before = GC.GetAllocatedBytesForCurrentThread();
        for (var index = 0; index < 100; index++)
        {
            using var access = model.EnterSemanticAccess(default);
        }
        return GC.GetAllocatedBytesForCurrentThread() - before;
    }
}
