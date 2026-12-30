using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ScopedExtensionLookupTests
{
    private sealed class Scope : ExtensionCacheScope
    {
        public bool CanCacheExtensionLookupResults { get; set; }
    }

    [Fact]
    public void ReceiverLookupChecksReadinessOnEachEnumeration()
    {
        var scope = new Scope();
        var receiver = Named("Lib", "Example.First");
        Set(receiver, "get_UnderlyingSymbol", receiver);
        var calls = 0;
        var cache = new BinderExtensionCache<string>((name, type, partial) =>
        {
            Assert.Null(name);
            Assert.Same(receiver, type);
            Assert.True(partial);
            return [(++calls).ToString()];
        });

        var query = cache.Lookup(scope, null, receiver, true);
        Assert.Equal(0, calls);
        Assert.Equal("1", Assert.Single(query));
        scope.CanCacheExtensionLookupResults = true;
        Assert.False(cache.TryGetCachedInScope(scope, null, receiver, true, out var missing));
        Assert.Empty(missing);
        Assert.Equal("2", Assert.Single(query));
        Assert.Equal("2", Assert.Single(query));
        Assert.True(cache.TryGetCachedInScope(scope, null, receiver, true, out var hit));
        Assert.Equal("2", Assert.Single(hit));

        scope.CanCacheExtensionLookupResults = false;
        Assert.False(cache.TryGetCachedInScope(scope, null, receiver, true, out var hidden));
        Assert.Empty(hidden);
        Assert.Equal("3", Assert.Single(query));
    }

    [Fact]
    public void NameLookupCachesOnlyCompletedScopesAndSeparatesCase()
    {
        var scope = new Scope();
        var calls = 0;
        var cache = new BinderExtensionNameCache(name =>
        {
            calls++;
            return [Make<MethodSymbol>(SymbolKind.Method, name)];
        });
        var query = cache.Lookup(scope, "Read");
        Assert.Equal(0, calls);
        var early = Assert.Single(query);
        scope.CanCacheExtensionLookupResults = true;
        var complete = Assert.Single(query);
        Assert.NotSame(early, complete);
        Assert.Same(complete, Assert.Single(query));
        Assert.Equal("read", Assert.Single(cache.Lookup(scope, "read")).Name);
        Assert.Equal(3, calls);
    }

    [Fact]
    public void InvalidRequestsDoNotConsultScopeOrFactories()
    {
        var scope = new UnavailableScope();
        var names = new BinderExtensionNameCache(_ => throw new InvalidOperationException());
        Assert.Empty(names.Lookup(scope, null));
        Assert.Empty(names.Lookup(scope, ""));

        var cache = new BinderExtensionCache<string>((_, _, _) => throw new InvalidOperationException());
        foreach (var receiver in new[] { null, Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error) })
        {
            Assert.Empty(cache.Lookup(scope, "Read", receiver, false));
            Assert.False(cache.TryGetCachedInScope(scope, "Read", receiver, false, out var missing));
            Assert.Empty(missing);
        }
    }

    private sealed class UnavailableScope : ExtensionCacheScope
    {
        public bool CanCacheExtensionLookupResults => throw new InvalidOperationException();
    }
}
