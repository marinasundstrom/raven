using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.CodeGen.Async;

public sealed class YieldFromCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_YieldElementContext_ConvertsRepresentableConstants()
    {
        var method = Compile("""
            class Counter {
                func Values() -> IEnumerable<byte> {
                    yield 255
                    let done = (yield 0)
                }
            }
            """);
        var values = (IEnumerable<byte>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), null)!;
        Assert.Equal<byte>([255, 0], values);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_YieldElementContext_TargetTypesArrayLiterals()
    {
        var method = Compile("""
            class Counter {
                func Values() -> IEnumerable<int[]> {
                    yield [1, 2]
                    let done = (yield [3])
                }
            }
            """);
        var values = (IEnumerable<int[]>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), null)!;
        Assert.Collection(values, first => Assert.Equal<int>([1, 2], first), second => Assert.Equal<int>([3], second));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(true, 1)]
    [InlineData(false, 2)]
    public void DotNet_IteratorCatchFilterReadsCapturedParameterAfterYield(bool enabled, int expected)
    {
        var method = Compile("""
            class Counter {
                func Values(enabled: bool) -> IEnumerable<int> {
                    yield 0
                    var result = 0
                    try {
                        throw System.Exception()
                    } catch when enabled {
                        result = 1
                    } catch {
                        result = 2
                    }
                    yield result
                }
            }
            """);
        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [enabled])!;
        Assert.Equal<int>([0, expected], values);
    }

    [Theory]
    [InlineData("yield from source")]
    [InlineData("let done = (yield from source)")]
    public void Sync_DelegatesLazilyAndDisposes(string delegation)
    {
        var method = Compile($$"""
            class Counter {
                func Values(source: IEnumerable<int>) -> IEnumerable<long> {
                    yield 42
                    {{delegation}}
                    yield 99
                }
            }
            """);
        var started = 0;
        var disposed = 0;
        IEnumerable<int> Source()
        {
            started++;
            try
            {
                yield return 1;
                yield return 2;
            }
            finally { disposed++; }
        }
        var values = (IEnumerable<long>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [Source()])!;
        Assert.Equal(0, started);
        using (var iterator = values.GetEnumerator())
        {
            Assert.True(iterator.MoveNext());
            Assert.Equal(42, iterator.Current);
            Assert.Equal(0, started);
            Assert.True(iterator.MoveNext());
            Assert.Equal(1, iterator.Current);
            Assert.Equal(1, started);
        }
        Assert.Equal(1, disposed);
        Assert.Equal(new long[] { 42, 1, 2, 99 }, values.ToArray());
        Assert.Equal(2, disposed);
    }

    [Theory]
    [InlineData("yield from source")]
    [InlineData("let done = (yield from source)")]
    public async Task Async_DelegatesAndAwaitsEarlyDisposal(string delegation)
    {
        var method = Compile($$"""
            class Counter {
                async func Values(source: IAsyncEnumerable<int>, [EnumeratorCancellation] token: CancellationToken) -> IAsyncEnumerable<int> {
                    {{delegation}}
                    yield 99
                }
            }
            """);
        var source = new TrackingAsyncEnumerable();
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source, default(CancellationToken)])!;
        Assert.Equal(0, source.Started);
        var iterator = values.GetAsyncEnumerator();
        Assert.True(await iterator.MoveNextAsync());
        Assert.Equal(1, iterator.Current);
        var disposal = iterator.DisposeAsync();
        Assert.False(disposal.IsCompleted);
        Assert.Equal(1, source.DisposeStarted);
        source.ReleaseDisposal();
        await disposal;
        Assert.Equal(1, source.Disposed);
        Assert.False(await iterator.MoveNextAsync());
        await iterator.DisposeAsync();
        Assert.Equal(1, source.Disposed);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Async_ForwardsCombinedCancellationAndDisposesOnFailure(bool cancelMethodToken)
    {
        var method = Compile("""
            class Counter {
                async func Values(source: IAsyncEnumerable<int>, [EnumeratorCancellation] token: CancellationToken) -> IAsyncEnumerable<int> {
                    yield from source
                }
            }
            """);
        var source = new TrackingAsyncEnumerable();
        source.ReleaseDisposal();
        using var methodCancellation = new CancellationTokenSource();
        using var consumerCancellation = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source, methodCancellation.Token])!;
        await using var iterator = values.GetAsyncEnumerator(consumerCancellation.Token);
        Assert.True(await iterator.MoveNextAsync());
        Assert.True(source.Token.CanBeCanceled);
        (cancelMethodToken ? methodCancellation : consumerCancellation).Cancel();
        Assert.True(source.Token.IsCancellationRequested);
        await Assert.ThrowsAnyAsync<OperationCanceledException>(async () => _ = await iterator.MoveNextAsync());
        Assert.Equal(1, source.Disposed);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public async Task Async_CompletesDelegationAndContinues(bool useRuntimeAsync)
    {
        var method = Compile("""
            class Counter {
                async func Values(source: IAsyncEnumerable<int>) -> IAsyncEnumerable<int> {
                    yield 42
                    yield from source
                    yield 99
                }
            }
            """, useRuntimeAsync);
        var source = new TrackingAsyncEnumerable();
        source.ReleaseDisposal();
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source])!;
        var result = new List<int>();
        await foreach (var value in values) result.Add(value);
        Assert.Equal(new[] { 42, 1, 2, 99 }, result);
        Assert.Equal(1, source.Disposed);
    }

    [Fact]
    public async Task Async_PendingMoveNextCancelsWithoutBlocking()
    {
        var method = Compile("""
            class Counter {
                async func Values(source: IAsyncEnumerable<int>, [EnumeratorCancellation] token: CancellationToken) -> IAsyncEnumerable<int> {
                    yield from source
                }
            }
            """);
        var source = new TrackingAsyncEnumerable();
        source.ReleaseDisposal();
        using var cancellation = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source, cancellation.Token])!;
        await using var iterator = values.GetAsyncEnumerator();
        Assert.True(await iterator.MoveNextAsync());
        source.BlockNext = true;
        var pending = iterator.MoveNextAsync();
        Assert.False(pending.IsCompleted);
        cancellation.Cancel();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(async () => _ = await pending);
        Assert.Equal(1, source.Disposed);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public async Task DotNetLinkedTokenDetachesAfterDelegatedCleanup(bool throwOnDispose)
    {
        var method = Compile("""
            class Counter {
                async func Values(source: IAsyncEnumerable<int>, [EnumeratorCancellation] token: CancellationToken) -> IAsyncEnumerable<int> {
                    yield from source
                }
            }
            """);
        var source = new TrackingAsyncEnumerable { ThrowOnDispose = throwOnDispose };
        using var original = new CancellationTokenSource();
        using var supplied = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source, original.Token])!;
        var iterator = values.GetAsyncEnumerator(supplied.Token);
        Assert.True(await iterator.MoveNextAsync());
        Assert.True(source.Token.CanBeCanceled);
        Assert.NotEqual(original.Token, source.Token);
        Assert.NotEqual(supplied.Token, source.Token);
        var disposal = iterator.DisposeAsync();
        Assert.False(disposal.IsCompleted);
        source.ReleaseDisposal();
        if (throwOnDispose)
            await Assert.ThrowsAsync<InvalidOperationException>(async () => await disposal);
        else
            await disposal;

        original.Cancel();
        supplied.Cancel();
        Assert.False(source.Token.IsCancellationRequested);
        Assert.Equal(1, source.Disposed);
    }

    [Fact]
    public async Task Async_OuterFinallyRunsWhenDelegatedDisposalThrows()
    {
        var method = Compile("""
            import System.*
            class Counter {
                async func Values(source: IAsyncEnumerable<int>, finished: Action) -> IAsyncEnumerable<int> {
                    try {
                        yield from source
                    } finally {
                        finished()
                    }
                }
            }
            """);
        var source = new TrackingAsyncEnumerable { ThrowOnDispose = true };
        source.ReleaseDisposal();
        var finished = 0;
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [source, (Action)(() => finished++)])!;
        var iterator = values.GetAsyncEnumerator();
        Assert.True(await iterator.MoveNextAsync());
        await Assert.ThrowsAsync<InvalidOperationException>(async () => await iterator.DisposeAsync());
        Assert.Equal(1, finished);
    }

    [Fact]
    public void Sync_OuterFinallyRunsOnEarlyDisposal()
    {
        var method = Compile("""
            import System.*
            class Counter {
                func Values(source: IEnumerable<int>, finished: Action) -> IEnumerable<int> {
                    try {
                        yield from source
                    } finally {
                        finished()
                    }
                }
            }
            """);
        var finished = 0;
        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [new[] { 1, 2 }, (Action)(() => finished++)])!;
        using (var iterator = values.GetEnumerator())
        {
            Assert.True(iterator.MoveNext());
            Assert.Equal(0, finished);
        }
        Assert.Equal(1, finished);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNet_IteratorEnumeratorDisposesRuntimeResource(bool stopEarly)
    {
        var method = Compile("""
            class Counter {
                func Values(source: System.Collections.IEnumerable) -> IEnumerable<int> {
                    for item in source {
                        yield 1
                        break
                    }
                    yield 2
                }
            }
            """);
        var disposals = 0;
        IEnumerable<int> Source()
        {
            try
            {
                yield return 7;
                yield return 8;
            }
            finally
            {
                disposals++;
            }
        }

        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [Source()])!;
        using (var iterator = values.GetEnumerator())
        {
            Assert.True(iterator.MoveNext());
            Assert.Equal(1, iterator.Current);
            Assert.Equal(0, disposals);
            if (!stopEarly)
            {
                Assert.True(iterator.MoveNext());
                Assert.Equal(2, iterator.Current);
                Assert.Equal(1, disposals);
            }
        }
        Assert.Equal(1, disposals);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_IteratorEnumeratorAdvancesStructInPlace()
    {
        var method = Compile("""
            class Counter {
                func Values(source: List<int>) -> IEnumerable<int> {
                    for item in source {
                        yield item
                    }
                }
            }
            """);
        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [new List<int> { 1, 2 }])!;
        Assert.Equal<int>([1, 2], values.Take(3));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("int", int.MaxValue - 1, int.MaxValue, 1, 2)]
    [InlineData("int", int.MaxValue - 1, int.MaxValue, 2, 1)]
    [InlineData("int", int.MinValue + 1, int.MinValue, -1, 2)]
    [InlineData("int", 0, int.MinValue, int.MinValue, 2)]
    [InlineData("long", long.MaxValue - 1, long.MaxValue, 1L, 2)]
    [InlineData("long", long.MaxValue - 1, long.MaxValue, 2L, 1)]
    [InlineData("long", long.MinValue + 1, long.MinValue, -1L, 2)]
    [InlineData("long", 0L, long.MinValue, long.MinValue, 2)]
    public void DotNet_IteratorRangeStopsBeforeOverflowAfterContinue(string type, object start, object limit, object step, int count)
    {
        var method = Compile($$"""
            class Counter {
                func Values(first: {{type}}, last: {{type}}, stride: {{type}}) -> IEnumerable<{{type}}> {
                    for value in first..=last by stride {
                        yield value
                        continue
                    }
                }
            }
            """);
        var values = (System.Collections.IEnumerable)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [start, limit, step])!;
        // Bound enumeration even if the counter wraps to the opposite limit.
        Assert.Equal<object>(count == 1 ? [start] : [start, limit], values.Cast<object>().Take(count + 1));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("IEnumerable<int>", "source")]
    [InlineData("int[]", "source")]
    [InlineData("int[]", "1..5")]
    public void DotNet_LabeledTransfersAfterYieldLeaveInnerCleanupOnce(string sourceType, string collection)
    {
        var method = Compile($$"""
            import System.*
            class Counter {
                func Values(source: {{sourceType}}, note: Action<int>) -> IEnumerable<int> {
                    outer: for item in {{collection}} {
                        for inner in 1..3 {
                            try {
                                yield item
                                if item == 1 {
                                    continue outer
                                }
                                break outer
                            } finally {
                                note(item)
                            }
                        }
                        yield 99
                    }
                    yield 42
                }
            }
            """);
        var cleanup = new List<int>();
        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!),
            [new[] { 1, 2, 3, 4 }, (Action<int>)cleanup.Add])!;
        using var iterator = values.GetEnumerator();
        Assert.True(iterator.MoveNext());
        Assert.Equal(1, iterator.Current);
        Assert.Empty(cleanup);
        Assert.True(iterator.MoveNext());
        Assert.Equal(2, iterator.Current);
        Assert.Equal<int>([1], cleanup);
        Assert.True(iterator.MoveNext());
        Assert.Equal(42, iterator.Current);
        Assert.False(iterator.MoveNext());
        Assert.Equal<int>([1, 2], cleanup);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    [InlineData(5)]
    public void DotNet_NestedFinallyRunsOncePerEnteredRegion(int stopAfter)
    {
        var method = Compile("""
            import System.*
            class Counter {
                func Values(note: Action<int>) -> IEnumerable<int> {
                    try {
                        yield 1
                        try {
                            yield 2
                            yield 3
                        } finally {
                            note(20)
                        }
                        yield 4
                    } finally {
                        note(10)
                    }
                    yield 5
                }
            }
            """);
        var events = new List<int>();
        var values = (IEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [(Action<int>)events.Add])!;
        using (var iterator = values.GetEnumerator())
        {
            for (var i = 1; i <= stopAfter; i++)
            {
                Assert.True(iterator.MoveNext());
                Assert.Equal(i, iterator.Current);
                Assert.Equal<int>(i switch { 4 => [20], 5 => [20, 10], _ => [] }, events);
            }
        }
        Assert.Equal<int>(stopAfter == 1 ? [10] : [20, 10], events);
    }

    [Fact]
    public async Task Async_CanDelegateSynchronousSequence()
    {
        var method = Compile("""
            class Counter {
                async func Values(source: IEnumerable<int>) -> IAsyncEnumerable<int> {
                    yield from source
                }
            }
            """);
        var values = (IAsyncEnumerable<int>)method.Invoke(Activator.CreateInstance(method.DeclaringType!), [new[] { 1, 2 }])!;
        var result = new List<int>();
        await foreach (var value in values) result.Add(value);
        Assert.Equal(new[] { 1, 2 }, result);
    }

    private sealed class TrackingAsyncEnumerable : IAsyncEnumerable<int>, IAsyncEnumerator<int>
    {
        private readonly TaskCompletionSource _disposeCompletion = new(TaskCreationOptions.RunContinuationsAsynchronously);
        public bool BlockNext { get; set; }
        public bool ThrowOnDispose { get; set; }
        public int Started { get; private set; }
        public int DisposeStarted { get; private set; }
        public int Disposed { get; private set; }
        public CancellationToken Token { get; private set; }
        public int Current { get; private set; }
        public IAsyncEnumerator<int> GetAsyncEnumerator(CancellationToken cancellationToken = default)
        {
            Started++;
            Token = cancellationToken;
            return this;
        }
        public async ValueTask<bool> MoveNextAsync()
        {
            Token.ThrowIfCancellationRequested();
            if (BlockNext)
                await Task.Delay(Timeout.Infinite, Token);
            return ++Current <= 2;
        }
        public async ValueTask DisposeAsync()
        {
            DisposeStarted++;
            await _disposeCompletion.Task;
            Disposed++;
            if (ThrowOnDispose)
                throw new InvalidOperationException("disposal failed");
        }
        public void ReleaseDisposal() => _disposeCompletion.TrySetResult();
    }

    private static MethodInfo Compile(string body, bool useRuntimeAsync = false)
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*
            import System.Runtime.CompilerServices.*
            import System.Threading.*
            import System.Threading.Tasks.*

            """ + "\n" + body);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("yield_from_test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, useRuntimeAsync: useRuntimeAsync))
            .AddSyntaxTrees(tree).AddReferences(references);
        using var pe = new MemoryStream();
        var result = compilation.Emit(pe);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var loaded = TestAssemblyLoader.LoadFromStream(pe, references);
        return loaded.Assembly.GetType("Counter", true)!.GetMethod("Values", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)!;
    }
}
