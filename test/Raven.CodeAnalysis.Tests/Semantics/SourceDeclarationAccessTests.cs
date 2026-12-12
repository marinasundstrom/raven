namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class SourceDeclarationAccessTests
{
    [Fact]
    public async Task SynchronousOwnerCanReenterWithoutReleasingTheGate()
    {
        var compilation = Compilation.Create("Test");
        using var owner = compilation.EnterSourceDeclarationAccess(default);
        Assert.NotNull(owner);
        using var nested = compilation.EnterSourceDeclarationAccess(default, tryEnter: true);
        Assert.NotNull(nested);
        using var asyncNested = await compilation.EnterSourceDeclarationAccessAsync(default, tryEnter: true);
        Assert.NotNull(asyncNested);
        nested.Dispose();
        asyncNested.Dispose();

        // Simulate an independent document without inheriting the owner's AsyncLocal.
        Task<bool> contender;
        using (ExecutionContext.SuppressFlow())
        {
            contender = Task.Run(() =>
            {
                using var lease = compilation.EnterSourceDeclarationAccess(default, tryEnter: true);
                return lease is not null;
            });
        }

        Assert.False(await contender);
        owner.Dispose();
        owner.Dispose();
        using var next = await compilation.EnterSourceDeclarationAccessAsync(default, tryEnter: true);
        Assert.NotNull(next);
        Assert.Null(compilation.EnterSourceDeclarationAccess(default, tryEnter: true));
    }

    [Fact]
    public async Task AsyncOwnerEstablishesNestedAmbientScopesInTheCaller()
    {
        var compilation = Compilation.Create("Test");
        using var owner = await compilation.EnterSourceDeclarationAccessAsync(default);
        Assert.NotNull(owner);
        Assert.Null(await compilation.EnterSourceDeclarationAccessAsync(default, tryEnter: true));
        using (compilation.EnterAmbientSourceDeclarationAccess())
        {
            using (compilation.EnterAmbientSourceDeclarationAccess())
            {
                using var nested = compilation.EnterSourceDeclarationAccess(default, tryEnter: true);
                Assert.NotNull(nested);
            }

            using var stillNested = await compilation.EnterSourceDeclarationAccessAsync(default, tryEnter: true);
            Assert.NotNull(stillNested);
        }

        Assert.Null(compilation.EnterSourceDeclarationAccess(default, tryEnter: true));
        owner.Dispose();
        using var next = compilation.EnterSourceDeclarationAccess(default, tryEnter: true);
        Assert.NotNull(next);
    }

    [Fact]
    public async Task CompletionReleasesQueuedRequestsBeforeOwnerDisposes()
    {
        var compilation = Compilation.Create("Test");
        using var owner = await compilation.EnterSourceDeclarationAccessAsync(default);
        Assert.NotNull(owner);
        Assert.False(compilation.SourceDeclarationsComplete);
        var first = compilation.EnterSourceDeclarationAccessAsync(default).AsTask();
        var second = compilation.EnterSourceDeclarationAccessAsync(default).AsTask();
        Assert.False(first.IsCompleted);
        Assert.False(second.IsCompleted);

        compilation.MarkSourceDeclarationsComplete();
        Assert.True(compilation.SourceDeclarationsComplete);
        using var a = await first.WaitAsync(TimeSpan.FromSeconds(10));
        using var b = await second.WaitAsync(TimeSpan.FromSeconds(10));
        Assert.NotNull(a);
        Assert.NotNull(b);
        owner.Dispose();
        using var next = compilation.EnterSourceDeclarationAccess(default, tryEnter: true);
        Assert.NotNull(next);
    }

    [Fact]
    public async Task CancelledWaitDoesNotStealOrReleaseTheLease()
    {
        var compilation = Compilation.Create("Test");
        using var owner = await compilation.EnterSourceDeclarationAccessAsync(default);
        using var cancellation = new CancellationTokenSource();
        var waiting = compilation.EnterSourceDeclarationAccessAsync(cancellation.Token).AsTask();
        Assert.False(waiting.IsCompleted);
        cancellation.Cancel();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => waiting.WaitAsync(TimeSpan.FromSeconds(10)));
        Assert.True(waiting.IsCanceled);
        Assert.ThrowsAny<OperationCanceledException>(() => compilation.EnterSourceDeclarationAccess(cancellation.Token, tryEnter: true));
        Assert.Null(compilation.EnterSourceDeclarationAccess(default, tryEnter: true));

        var next = compilation.EnterSourceDeclarationAccessAsync(default).AsTask();
        owner!.Dispose();
        using var acquired = await next.WaitAsync(TimeSpan.FromSeconds(10));
        Assert.NotNull(acquired);
        Assert.Null(await compilation.EnterSourceDeclarationAccessAsync(default, tryEnter: true));
    }
}
