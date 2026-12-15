using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class SemanticAccessTests
{
    [Fact]
    public async Task NestedQueriesDoNotReleaseTheOwningModelOrCompilation()
    {
        var (first, second) = Models();
        using var owner = first.EnterSemanticAccess(default);
        using (first.EnterSemanticAccess(default))
        using (first.TryEnterSemanticAccess(default))
        using (await first.EnterSemanticAccessAsync(default))
        using (await first.TryEnterSemanticAccessAsync(default))
        using (var sibling = second.TryEnterSemanticAccess(default))
            Assert.NotNull(sibling);

        Task contender;
        using (ExecutionContext.SuppressFlow())
        {
            contender = Task.Run(async () =>
            {
                Assert.Null(first.TryEnterSemanticAccess(default));
                Assert.Null(await second.TryEnterSemanticAccessAsync(default));
            });
        }
        await contender.WaitAsync(TimeSpan.FromSeconds(10));
        owner.Dispose();
        owner.Dispose();
        using var next = await first.TryEnterSemanticAccessAsync(default);
        Assert.NotNull(next);
        Assert.Null(second.TryEnterSemanticAccess(default));
    }

    [Fact]
    public async Task AsyncOwnerUsesAmbientAccessOnlyInsideTheCallingScope()
    {
        var (model, sibling) = Models();
        using var owner = await model.EnterSemanticAccessAsync(default);
        Assert.Null(model.TryEnterSemanticAccess(default));
        Assert.Null(await sibling.TryEnterSemanticAccessAsync(default));

        using (model.EnterAmbientSemanticAccess())
        {
            using (model.EnterAmbientSemanticAccess())
            {
                using var nested = model.TryEnterSemanticAccess(default);
                using var crossDocument = await sibling.TryEnterSemanticAccessAsync(default);
                Assert.NotNull(nested);
                Assert.NotNull(crossDocument);
            }

            using var stillNested = await model.TryEnterSemanticAccessAsync(default);
            Assert.NotNull(stillNested);
        }

        Assert.Null(await model.TryEnterSemanticAccessAsync(default));
        owner.Dispose();
        using var next = sibling.TryEnterSemanticAccess(default);
        Assert.NotNull(next);
    }

    [Fact]
    public async Task CompletingDeclarationsUnblocksOtherDocumentsButKeepsTheModelLocked()
    {
        var (model, sibling) = Models();
        using var owner = await model.EnterSemanticAccessAsync(default);
        var waiting = sibling.EnterSemanticAccessAsync(default).AsTask();
        Assert.False(waiting.IsCompleted);
        model.Compilation.MarkSourceDeclarationsComplete();
        using var other = await waiting.WaitAsync(TimeSpan.FromSeconds(10));
        Assert.Null(model.TryEnterSemanticAccess(default));
        Assert.Null(await model.TryEnterSemanticAccessAsync(default));
        owner.Dispose();
        using var next = await model.TryEnterSemanticAccessAsync(default);
        Assert.NotNull(next);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task CancelledWaitLeavesTheCurrentOwnerAndNextCallerIntact(bool declarationsComplete)
    {
        var (model, _) = Models();
        if (declarationsComplete)
            model.Compilation.MarkSourceDeclarationsComplete();

        using var owner = await model.EnterSemanticAccessAsync(default);
        using var cancellation = new CancellationTokenSource();
        var waiting = model.EnterSemanticAccessAsync(cancellation.Token).AsTask();
        Assert.False(waiting.IsCompleted);
        cancellation.Cancel();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => waiting.WaitAsync(TimeSpan.FromSeconds(10)));
        Assert.Null(model.TryEnterSemanticAccess(default));
        owner.Dispose();
        using var next = await model.TryEnterSemanticAccessAsync(default);
        Assert.NotNull(next);
    }

    [Fact]
    public async Task CancelledDocumentAcquisitionCanBeRetried()
    {
        var (model, _) = Models();
        model.Compilation.MarkSourceDeclarationsComplete();
        var cancelled = new CancellationToken(true);
        Assert.ThrowsAny<OperationCanceledException>(() => model.EnterSemanticAccess(cancelled));
        Assert.ThrowsAny<OperationCanceledException>(() => model.TryEnterSemanticAccess(cancelled));
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => model.TryEnterSemanticAccessAsync(cancelled).AsTask());
        using var next = await model.TryEnterSemanticAccessAsync(default);
        Assert.NotNull(next);
    }

    private static (SemanticModel First, SemanticModel Second) Models()
    {
        var first = SyntaxTree.ParseText("let x = 1");
        var second = SyntaxTree.ParseText("let y = 2");
        var compilation = Compilation.Create("Access", [first, second]);
        return (new SemanticModel(compilation, first), new SemanticModel(compilation, second));
    }
}
