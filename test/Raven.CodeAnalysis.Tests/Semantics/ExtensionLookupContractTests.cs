using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionLookupContractTests
{
    [Fact]
    public void DefaultAndExplicitEmptyResultsAreSafeAndEqual()
    {
        var empty = default(ExtensionMemberLookupResult);
        Assert.True(empty.IsEmpty);
        Assert.Empty(empty.InstanceMethods);
        Assert.Empty(empty.InstanceProperties);
        Assert.Empty(empty.StaticMethods);
        Assert.Empty(empty.StaticProperties);
        Assert.True(empty == ExtensionMemberLookupResult.Empty);
        var explicitEmpty = new ExtensionMemberLookupResult(instanceMethods: [], instanceProperties: default,
            staticMethods: default, staticProperties: []);
        Assert.True(empty == explicitEmpty);
        Assert.Equal(empty.GetHashCode(), explicitEmpty.GetHashCode());
    }

    [Fact]
    public void ResultEqualityIncludesAllFourCollections()
    {
        var symbols = new Services();
        var result = ExtensionMemberLookup.Lookup(symbols, symbols.Receiver);
        Assert.False(result.IsEmpty);
        Assert.True(result == new ExtensionMemberLookupResult(result.InstanceMethods, result.InstanceProperties,
            result.StaticMethods, result.StaticProperties));
        Assert.True(result != new ExtensionMemberLookupResult([], result.InstanceProperties, result.StaticMethods, result.StaticProperties));
        Assert.True(result != new ExtensionMemberLookupResult(result.InstanceMethods, [], result.StaticMethods, result.StaticProperties));
        Assert.True(result != new ExtensionMemberLookupResult(result.InstanceMethods, result.InstanceProperties, [], result.StaticProperties));
        Assert.True(result != new ExtensionMemberLookupResult(result.InstanceMethods, result.InstanceProperties, result.StaticMethods, []));
    }

    [Theory]
    [InlineData(ExtensionMemberKinds.InstanceMethods)]
    [InlineData(ExtensionMemberKinds.StaticProperties)]
    [InlineData(ExtensionMemberKinds.InstanceProperties | ExtensionMemberKinds.StaticMethods)]
    [InlineData(ExtensionMemberKinds.All)]
    public void LiveAndCachedLookupRequestOnlySelectedKinds(ExtensionMemberKinds kinds)
    {
        var services = new Services();
        var live = ExtensionMemberLookup.Lookup(services, services.Receiver, "Ma", true, kinds);
        Assert.Equal(kinds, services.Live);
        Assert.Equal(ExtensionMemberKinds.None, services.Cached);
        Assert.True(ExtensionMemberLookup.TryGetCached(services, services.Receiver, out var cached, "Ma", true, kinds));
        Assert.Equal(kinds, services.Cached);
        Assert.True(live == cached);
        Assert.Equal(kinds.HasFlag(ExtensionMemberKinds.InstanceMethods), !live.InstanceMethods.IsEmpty);
        Assert.Equal(kinds.HasFlag(ExtensionMemberKinds.InstanceProperties), !live.InstanceProperties.IsEmpty);
        Assert.Equal(kinds.HasFlag(ExtensionMemberKinds.StaticMethods), !live.StaticMethods.IsEmpty);
        Assert.Equal(kinds.HasFlag(ExtensionMemberKinds.StaticProperties), !live.StaticProperties.IsEmpty);
    }

    [Fact]
    public void ACacheMissPreservesOtherHitsWithoutRunningLiveLookup()
    {
        var services = new Services { Available = ExtensionMemberKinds.InstanceProperties | ExtensionMemberKinds.StaticProperties };
        Assert.False(ExtensionMemberLookup.TryGetCached(services, services.Receiver, out var result));
        Assert.Equal(ExtensionMemberKinds.All, services.Cached);
        Assert.Equal(ExtensionMemberKinds.None, services.Live);
        Assert.Empty(result.InstanceMethods);
        Assert.Empty(result.StaticMethods);
        Assert.Equal(services.InstanceProperties, result.InstanceProperties);
        Assert.Equal(services.StaticProperties, result.StaticProperties);
    }

    [Fact]
    public void EmptyAndDefaultCachedArraysAreCompletedHits()
    {
        var services = new Services { InstanceMethods = default, StaticMethods = [], InstanceProperties = [], StaticProperties = default };
        Assert.True(ExtensionMemberLookup.TryGetCached(services, services.Receiver, out var result));
        Assert.True(result.IsEmpty);
        Assert.Empty(result.StaticProperties);
        Assert.True(ExtensionMemberLookup.Lookup(services, services.Receiver).IsEmpty);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DistinctLookupRetainsTheFirstSymbolAndSourceOrder(bool stream)
    {
        var first = Method("First");
        var second = Method("Second");
        var third = Method("Third");
        var services = new Services
        {
            Stream = stream,
            InstanceMethods = [first, second, Method("First"), third, second],
            StaticProperties = [Property("Name"), Property("Name")]
        };
        var live = ExtensionMemberLookup.Lookup(services, services.Receiver);
        Assert.True(ExtensionMemberLookup.TryGetCached(services, services.Receiver, out var cached));
        foreach (var result in new[] { live, cached })
        {
            Assert.Equal(new[] { first, second, third }, result.InstanceMethods);
            Assert.Same(services.StaticProperties[0], Assert.Single(result.StaticProperties));
        }
        Assert.Equal(stream, services.Disposed);
    }

    [Fact]
    public void DistinctCacheHitsReuseStorage()
    {
        var services = new Services { InstanceMethods = [Method("A"), Method("B")] };
        Assert.True(ExtensionMemberLookup.TryGetCached(services, services.Receiver, out var result));
        Assert.True(services.InstanceMethods == result.InstanceMethods);
        Assert.True(services.StaticProperties == result.StaticProperties);
    }

    [Fact]
    public void MissingOrErrorReceiverAndEmptyFilterSkipAllServices()
    {
        var services = new Services();
        var error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        foreach (var receiver in new TypeSymbol?[] { null, error, services.Receiver })
        {
            var kinds = ReferenceEquals(receiver, services.Receiver) ? ExtensionMemberKinds.None : ExtensionMemberKinds.All;
            Assert.True(ExtensionMemberLookup.Lookup(services, receiver, kinds: kinds).IsEmpty);
            Assert.False(ExtensionMemberLookup.TryGetCached(services, receiver, out var cached, kinds: kinds));
            Assert.True(cached.IsEmpty);
        }
        Assert.Equal(ExtensionMemberKinds.None, services.Live | services.Cached);
    }

    [Fact]
    public void OrderedImportsKeepTheFirstCandidateAcrossScopesAndParents()
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imports");
        var typeScope = Named("Reference", "Example.Container");
        var type = Named("Reference", "Example.Type");
        var local = Method("Read");
        var other = Method("ReadMore");
        var direct = Method("read");
        var inherited = Method("ReadLast");
        var visits = new List<NamespaceOrTypeSymbol>();
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        candidates.AddImports([scope, typeScope], [type], (name: "Read", partial: true), (state, current) =>
        {
            Assert.Equal(("Read", true), state);
            visits.Add(current);
            if (ReferenceEquals(current, scope))
                return [local];
            if (ReferenceEquals(current, typeScope))
                return [Method("Read"), other];
            return [direct, Method("ReadMore")];
        });
        var beforeParent = candidates.ToImmutable();
        candidates.AddRange([Method("Read"), inherited]);

        Assert.Collection(visits, item => Assert.Same(scope, item), item => Assert.Same(typeScope, item),
            item => Assert.Same(type, item));
        Assert.Collection(beforeParent, item => Assert.Same(local, item), item => Assert.Same(other, item),
            item => Assert.Same(direct, item));
        Assert.Collection(candidates.ToImmutable(), item => Assert.Same(local, item), item => Assert.Same(other, item),
            item => Assert.Same(direct, item), item => Assert.Same(inherited, item));
    }

    [Fact]
    public void EmptyAndSingletonCandidateRangesSkipIdentityConstruction()
    {
        var candidates = new ExtensionCandidateBuilder<PropertySymbol>();
        candidates.AddRange([]);
        Assert.Empty(candidates.ToImmutable());
        // The proxy rejects identity queries until UnderlyingSymbol is configured.
        var only = Make<PropertySymbol>(SymbolKind.Property, "Only");
        candidates.AddRange([only]);
        candidates.AddRange([]);
        Assert.Same(only, Assert.Single(candidates.ToImmutable()));
    }

    [Fact]
    public void DuplicateRangesReadTheFirstIdentityOnlyOnce()
    {
        var first = Property("Count");
        ((IdentityProxy)(object)first).ReadOnce.Add("get_UnderlyingSymbol");
        var candidates = new ExtensionCandidateBuilder<PropertySymbol>();
        candidates.AddRange([first, Property("Count")]);
        candidates.AddRange([Property("Count")]);
        Assert.Same(first, Assert.Single(candidates.ToImmutable()));
        var last = Property("Length");
        candidates.AddRange([last, Property("Count")]);
        Assert.Collection(candidates.ToImmutable(), item => Assert.Same(first, item), item => Assert.Same(last, item));
    }

    [Fact]
    public void FailedImportEnumerationDisposesTheEnumeratorAndStopsTraversal()
    {
        var disposed = false;
        var calls = 0;
        IEnumerable<MethodSymbol> Failing()
        {
            try
            {
                yield return Method("Read");
                throw new InvalidOperationException("scope failure");
            }
            finally
            {
                disposed = true;
            }
        }

        var scope = Named("Reference", "Example.Container");
        var candidates = new ExtensionCandidateBuilder<MethodSymbol>();
        var error = Assert.Throws<InvalidOperationException>(() =>
            candidates.AddImports([scope], [scope], Failing(), (items, _) =>
            {
                calls++;
                return items;
            }));
        Assert.Equal("scope failure", error.Message);
        Assert.True(disposed);
        Assert.Equal(1, calls);
    }

    private static MethodSymbol Method(string name)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_UnderlyingSymbol", method);
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_Arity", 0);
        return method;
    }

    private static PropertySymbol Property(string name)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        Set(property, "get_UnderlyingSymbol", property);
        Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        return property;
    }

    private sealed class Services : ExtensionLookupServices
    {
        public TypeSymbol Receiver { get; } = Named("Reference", "Example.Receiver");
        public ExtensionMemberKinds Live { get; private set; }
        public ExtensionMemberKinds Cached { get; private set; }
        public ExtensionMemberKinds Available { get; init; } = ExtensionMemberKinds.All;
        public bool Stream { get; init; }
        public bool Disposed { get; private set; }
        public ImmutableArray<MethodSymbol> InstanceMethods { get; init; } = [Method("InstanceMethods")];
        public ImmutableArray<PropertySymbol> InstanceProperties { get; init; } = [Property("InstanceProperties")];
        public ImmutableArray<MethodSymbol> StaticMethods { get; init; } = [Method("StaticMethods")];
        public ImmutableArray<PropertySymbol> StaticProperties { get; init; } = [Property("StaticProperties")];

        public IEnumerable<MethodSymbol> LookupExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Check(name, receiverType, includePartialMatches);
            Live |= ExtensionMemberKinds.InstanceMethods;
            return Stream ? Enumerate() : InstanceMethods;
        }

        public bool TryGetCachedExtensionMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
            out ImmutableArray<MethodSymbol> members)
        {
            Check(name, receiverType, includePartialMatches);
            Cached |= ExtensionMemberKinds.InstanceMethods;
            members = InstanceMethods;
            return Available.HasFlag(ExtensionMemberKinds.InstanceMethods);
        }

        public IEnumerable<PropertySymbol> LookupExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Check(name, receiverType, includePartialMatches);
            Live |= ExtensionMemberKinds.InstanceProperties;
            return InstanceProperties;
        }

        public bool TryGetCachedExtensionProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
            out ImmutableArray<PropertySymbol> members)
        {
            Check(name, receiverType, includePartialMatches);
            Cached |= ExtensionMemberKinds.InstanceProperties;
            members = InstanceProperties;
            return Available.HasFlag(ExtensionMemberKinds.InstanceProperties);
        }

        public IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Check(name, receiverType, includePartialMatches);
            Live |= ExtensionMemberKinds.StaticMethods;
            return StaticMethods;
        }

        public bool TryGetCachedExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches,
            out ImmutableArray<MethodSymbol> members)
        {
            Check(name, receiverType, includePartialMatches);
            Cached |= ExtensionMemberKinds.StaticMethods;
            members = StaticMethods;
            return Available.HasFlag(ExtensionMemberKinds.StaticMethods);
        }

        public IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Check(name, receiverType, includePartialMatches);
            Live |= ExtensionMemberKinds.StaticProperties;
            return StaticProperties;
        }

        public bool TryGetCachedExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches,
            out ImmutableArray<PropertySymbol> members)
        {
            Check(name, receiverType, includePartialMatches);
            Cached |= ExtensionMemberKinds.StaticProperties;
            members = StaticProperties;
            return Available.HasFlag(ExtensionMemberKinds.StaticProperties);
        }

        private void Check(string? name, TypeSymbol receiverType, bool partial)
        {
            Assert.Same(Receiver, receiverType);
            Assert.Equal(partial ? "Ma" : null, name);
        }

        private IEnumerable<MethodSymbol> Enumerate()
        {
            try
            {
                foreach (var member in InstanceMethods)
                    yield return member;
            }
            finally
            {
                Disposed = true;
            }
        }
    }
}
