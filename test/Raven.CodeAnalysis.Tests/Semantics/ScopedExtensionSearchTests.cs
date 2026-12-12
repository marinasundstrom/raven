using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ScopedExtensionSearchTests
{
    private sealed class Forwarder(ExtensionSearch? source) : ExtensionBinder
    {
        protected override ExtensionSearch? GetExtensionSource(bool cachedOnly) => source;
    }

    private sealed class Unavailable : ExtensionBinder
    {
        protected override ExtensionSearch? GetExtensionSource(bool cachedOnly) => throw new InvalidOperationException();
    }

    private sealed class Scope : ExtensionCacheScope
    {
        public bool CanCacheExtensionLookupResults { get; set; }
    }

    private sealed class LazyScope(Lazy<ScopedExtensionSearch> search) : ExtensionBinder
    {
        protected override ExtensionSearch? GetExtensionSource(bool cachedOnly)
            => ScopedExtensionSearch.Resolve(search, cachedOnly);
    }

    [Fact]
    public void ColdProbesDoNotCreateTheLocalSearchOrFallThroughToParent()
    {
        var scope = new Scope { CanCacheExtensionLookupResults = true };
        var parent = new ExtensionAggregationTests.Parent([]);
        var receiver = parent.Receiver;
        Set(receiver, "get_UnderlyingSymbol", receiver);
        var search = new Lazy<ScopedExtensionSearch>(() =>
            new ScopedExtensionSearch(scope, new ExtensionAggregation(new ExtensionAggregationTests.LocalServices([]), parent, null, [], [])));
        var binder = new LazyScope(search);

        Assert.False(binder.TryGetCachedExtensionMethods(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionProperties(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionStaticMethods(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionStaticProperties(null, receiver, false, out _));
        Assert.False(search.IsValueCreated);
        Assert.Equal(ExtensionMemberKinds.None, parent.Cached | parent.Live);

        Assert.Single(binder.LookupExtensionMethods(null, receiver));
        Assert.True(search.IsValueCreated);
        Assert.True(binder.TryGetCachedExtensionMethods(null, receiver, false, out var cached));
        Assert.Same(parent.InstanceMethods[0], Assert.Single(cached));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LocalCacheSeparatesMemberKindsAndMatchModes(bool partial)
    {
        var scope = new Scope { CanCacheExtensionLookupResults = true };
        var parent = new ExtensionAggregationTests.Parent([]);
        var receiver = parent.Receiver;
        Set(receiver, "get_UnderlyingSymbol", receiver);
        var name = partial ? "Ma" : null;
        var aggregation = new ExtensionAggregation(new ExtensionAggregationTests.LocalServices([]), parent, null, [], []);
        var binder = new Forwarder(new ScopedExtensionSearch(scope, aggregation));

        Assert.False(ExtensionMemberLookup.TryGetCached(binder, receiver, out _, name, partial));
        Assert.Equal(ExtensionMemberKinds.None, parent.Cached | parent.Live);
        Assert.Same(parent.InstanceMethods[0], Assert.Single(binder.LookupExtensionMethods(name, receiver, partial)));
        Assert.True(binder.TryGetCachedExtensionMethods(name, receiver, partial, out var first));
        Assert.Same(parent.InstanceMethods[0], Assert.Single(first));
        Assert.False(binder.TryGetCachedExtensionStaticMethods(name, receiver, partial, out var missing));
        Assert.Empty(missing);
        Assert.False(ExtensionMemberLookup.TryGetCached(binder, receiver, out _, name, partial));

        var live = ExtensionMemberLookup.Lookup(binder, receiver, name, partial);
        Assert.Equal(ExtensionMemberKinds.All, parent.Live);
        Assert.Equal(ExtensionMemberKinds.None, parent.Cached);
        Assert.True(ExtensionMemberLookup.TryGetCached(binder, receiver, out var cached, name, partial));
        Assert.Same(parent.InstanceMethods[0], Assert.Single(cached.InstanceMethods));
        Assert.Same(parent.StaticMethods[0], Assert.Single(cached.StaticMethods));
        Assert.Same(parent.InstanceProperties[0], Assert.Single(cached.InstanceProperties));
        Assert.Same(parent.StaticProperties[0], Assert.Single(cached.StaticProperties));
        Assert.Same(Assert.Single(live.StaticMethods), Assert.Single(cached.StaticMethods));
        Assert.False(binder.TryGetCachedExtensionMethods(name, receiver, !partial, out _));

        scope.CanCacheExtensionLookupResults = false;
        Assert.False(ExtensionMemberLookup.TryGetCached(binder, receiver, out _, name, partial));
    }

    [Fact]
    public void NameSearchWaitsForEnumerationAndPublishesOnlyWhenReady()
    {
        var scope = new Scope();
        var method = ExtensionLookupContractTests.Method("Read");
        var parent = new ExtensionAggregationTests.Parent([method]);
        var aggregation = new ExtensionAggregation(new ExtensionAggregationTests.LocalServices([]), parent, null, [], []);
        var binder = new Forwarder(new ScopedExtensionSearch(scope, aggregation));
        var query = binder.LookupExtensionMethodsByName("Read");
        Assert.Equal(0, parent.NameCalls);
        Assert.Same(method, Assert.Single(query));
        scope.CanCacheExtensionLookupResults = true;
        Assert.Same(method, Assert.Single(query));
        Assert.Same(method, Assert.Single(query));
        Assert.Equal(2, parent.NameCalls);
    }

    [Fact]
    public void MissingParentProducesEmptyResultsAndCacheMisses()
    {
        var binder = new Forwarder(null);
        var receiver = Named("Lib", "Example.First");
        Assert.True(ExtensionMemberLookup.Lookup(binder, receiver).IsEmpty);
        Assert.Empty(binder.LookupExtensionMethodsByName("Read"));
        Assert.False(binder.TryGetCachedExtensionMethods(null, receiver, false, out var methods));
        Assert.False(binder.TryGetCachedExtensionStaticMethods(null, receiver, false, out var staticMethods));
        Assert.False(binder.TryGetCachedExtensionProperties(null, receiver, false, out var properties));
        Assert.False(binder.TryGetCachedExtensionStaticProperties(null, receiver, false, out var staticProperties));
        Assert.Empty(methods);
        Assert.Empty(staticMethods);
        Assert.Empty(properties);
        Assert.Empty(staticProperties);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void InvalidInputNeverOpensTheSearch(bool error)
    {
        var binder = new Unavailable();
        var receiver = error ? Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error) : null!;
        Assert.Empty(binder.LookupExtensionMethodsByName(error ? "" : null!));
        Assert.Empty(binder.LookupExtensionMethods(null, receiver));
        Assert.Empty(binder.LookupExtensionStaticMethods(null, receiver));
        Assert.Empty(binder.LookupExtensionProperties(null, receiver));
        Assert.Empty(binder.LookupExtensionStaticProperties(null, receiver));
        Assert.False(binder.TryGetCachedExtensionMethods(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionStaticMethods(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionProperties(null, receiver, false, out _));
        Assert.False(binder.TryGetCachedExtensionStaticProperties(null, receiver, false, out _));
    }
}
