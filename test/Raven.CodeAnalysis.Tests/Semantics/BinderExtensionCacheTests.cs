using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class BinderExtensionCacheTests
{
    private static NamedTypeSymbol Receiver(string name)
    {
        var receiver = Named("Lib", name);
        Set(receiver, "get_UnderlyingSymbol", receiver);
        return receiver;
    }

    [Fact]
    public void ColdProbeSkipsReceiverIdentity()
    {
        var cache = new BinderExtensionCache<string>((_, _, _) => throw new InvalidOperationException());
        // This fixture rejects any request for UnderlyingSymbol.
        Assert.False(cache.TryGetCached(null, Named("Lib", "Example.First"), false, out var missing));
        Assert.Empty(missing);
    }

    [Fact]
    public void EquivalentReceiversReuseCompletedResults()
    {
        var receiver = Receiver("Example.First");
        var equivalent = Receiver("Example.First");
        var calls = 0;
        var cache = new BinderExtensionCache<string>((name, type, partial) =>
        {
            Assert.Equal("Read", name);
            Assert.Same(receiver, type);
            Assert.True(partial);
            calls++;
            return ["ReadAll"];
        });

        Assert.False(cache.TryGetCached("Read", receiver, true, out var missing));
        Assert.Empty(missing);
        Assert.Equal(0, calls);
        var result = cache.GetOrAdd("Read", receiver, true);
        Assert.True(cache.TryGetCached("Read", equivalent, true, out var hit));
        Assert.True(result == hit);
        Assert.True(result == cache.GetOrAdd("Read", equivalent, true));
        Assert.Equal(1, calls);
    }

    [Fact]
    public void LookupKeysSeparateNamesModesAndReceiverTypes()
    {
        var first = Receiver("Example.First");
        var second = Receiver("Example.Second");
        var cache = new BinderExtensionCache<string>((name, type, partial) => [name ?? "*", type.Name, partial.ToString()]);
        cache.GetOrAdd("Read", first, false);
        Assert.False(cache.TryGetCached("read", first, false, out _));
        Assert.False(cache.TryGetCached("Read", first, true, out _));
        Assert.False(cache.TryGetCached("Read", second, false, out _));
        Assert.Equal("*", cache.GetOrAdd(null, first, false)[0]);
        Assert.False(cache.TryGetCached("", first, false, out _));
    }

    [Fact]
    public void ReentrantCacheProbeMissesUntilPublication()
    {
        var receiver = Receiver("Example.First");
        BinderExtensionCache<string>? cache = null;
        cache = new BinderExtensionCache<string>((name, type, partial) =>
        {
            Assert.False(cache!.TryGetCached(name, type, partial, out var pending));
            Assert.Empty(pending);
            return [];
        });

        Assert.Empty(cache.GetOrAdd(null, receiver, false));
        Assert.True(cache.TryGetCached(null, receiver, false, out var completed));
        Assert.Empty(completed);
    }

    [Fact]
    public void CacheProbeDoesNotRethrowFailedLookup()
    {
        var receiver = Receiver("Example.First");
        var cache = new BinderExtensionCache<string>((_, _, _) => throw new InvalidOperationException());
        Assert.Throws<InvalidOperationException>(() => cache.GetOrAdd(null, receiver, false));
        Assert.False(cache.TryGetCached(null, receiver, false, out var result));
        Assert.Empty(result);
    }

    [Fact]
    public void ConcurrentReadersShareOneComputation()
    {
        var receiver = Receiver("Example.First");
        var calls = 0;
        var cache = new BinderExtensionCache<int>((_, _, _) => [Interlocked.Increment(ref calls)]);
        Parallel.For(0, 32, _ => Assert.Equal(1, cache.GetOrAdd("Read", receiver, false).Single()));
        Assert.Equal(1, calls);
    }
}
