using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ExtensionConversionLookupTests
{
    private readonly SourceNamedTypeSymbol _source = Type("Source");
    private readonly SourceNamedTypeSymbol _target = Type("Target");
    private readonly ExtensionConversionLookup _lookup = new();

    [Fact]
    public void ReentrantDiscoveryIsLocalToOneLookupAndDoesNotPublishAnEmptySet()
    {
        var owner = Type("Conversions");
        var method = Operator(owner);
        var nested = new ExtensionConversionLookup();
        var other = new Services(() => [owner]);
        Services? host = null;
        host = new Services(() =>
        {
            Assert.True(_lookup.IsDiscovering);
            Assert.Empty(Find(host!));
            Assert.False(nested.IsDiscovering);
            Assert.Same(method, Assert.Single(nested.Candidates(other, _source, _target, true)));
            return [owner];
        });

        Assert.Same(method, Assert.Single(Find(host)));
        Assert.False(_lookup.IsDiscovering);
        Assert.Same(method, Assert.Single(Find(host)));
        Assert.Equal(1, host.Calls);
    }

    [Fact]
    public async Task ConcurrentReadersSeeTheFirstCompleteSnapshot()
    {
        var firstOwner = Type("First");
        Operator(firstOwner);
        var secondOwner = Type("Second");
        var expected = Operator(secondOwner);
        using var started = new ManualResetEventSlim();
        using var release = new ManualResetEventSlim();
        var limit = TimeSpan.FromSeconds(15);
        var slow = new Services(() =>
        {
            started.Set();
            Assert.True(release.Wait(limit));
            return [firstOwner];
        });
        var fast = new Services(() => [secondOwner]);

        // Keep the blocked reader off the pool. The test thread can publish
        // the competing snapshot without waiting for another worker.
        var first = Task.Factory.StartNew(() => Find(slow), CancellationToken.None,
            TaskCreationOptions.LongRunning, TaskScheduler.Default);
        try
        {
            Assert.True(started.Wait(limit));
            Assert.False(_lookup.IsDiscovering);
            var second = Find(fast);
            Assert.Same(expected, Assert.Single(second));
        }
        finally
        {
            release.Set();
        }
        Assert.Same(expected, Assert.Single(await first.WaitAsync(limit)));
        Assert.Same(expected, Assert.Single(Find(slow)));
        Assert.Equal(1, slow.Calls);
        Assert.Equal(1, fast.Calls);
    }

    [Fact]
    public void IncompleteDeclarationsDoNotFreezeAnEmptyResult()
    {
        var owner = Type("Conversions");
        var host = new Services(() => [owner]);
        Assert.Empty(Find(host, false));
        var method = Operator(owner);
        Assert.Same(method, Assert.Single(Find(host)));
        Assert.Same(method, Assert.Single(Find(host)));
        Assert.Equal(2, host.Calls);
    }

    [Fact]
    public void FailedEnumerationCanBeRetried()
    {
        var owner = Type("Conversions");
        var method = Operator(owner);
        Assert.Throws<InvalidOperationException>(() => Find(new Services(() => throw new InvalidOperationException())));
        Assert.False(_lookup.IsDiscovering);
        Assert.Same(method, Assert.Single(Find(new Services(() => [owner]))));
    }

    [Fact]
    public void OnlyConversionOperatorsWithReceiversAreCollected()
    {
        var owner = Type("Conversions");
        var explicitMethod = Operator(owner, "op_Explicit");
        var implicitMethod = Operator(owner);
        Operator(owner, "op_Implicit", MethodKind.Ordinary);
        _ = new SourceMethodSymbol("op_Explicit", _target, [], owner, owner, null, [], [], true, MethodKind.Conversion);
        var methods = Find(new Services(() => [owner]));
        Assert.Equal<MethodSymbol>([implicitMethod, explicitMethod], methods);
    }

    [Fact]
    public void GenericContainerIsConstructedForEachReceiverFromTheSameSnapshot()
    {
        var owner = Type("Conversions");
        var parameter = new SourceTypeParameterSymbol("T", owner, null, null, [], [], 0, TypeParameterConstraintKind.None, [], VarianceKind.None);
        owner.SetTypeParameters([parameter]);
        var method = new SourceMethodSymbol("op_Implicit", _target, [], owner, owner, null, [], [], true, MethodKind.Conversion);
        method.SetParameters([new SourceParameterSymbol("value", parameter, method, owner, null, [], [])]);
        var host = new Services(() => [owner]);
        foreach (var source in new[] { _source, Type("Other") })
        {
            var constructed = Assert.Single(_lookup.Candidates(host, source, _target, true));
            Assert.Same(method, constructed.OriginalDefinition);
            Assert.Same(source, Assert.Single(constructed.ContainingType!.TypeArguments));
            Assert.Same(source, Assert.Single(constructed.Parameters).Type);
        }
        Assert.Equal(1, host.Calls);
    }

    [Theory]
    [InlineData(TypeParameterConstraintKind.None, TypeKind.Class, true)]
    [InlineData(TypeParameterConstraintKind.ValueType, TypeKind.Struct, true)]
    [InlineData(TypeParameterConstraintKind.ValueType, TypeKind.Class, false)]
    public void GenericMethodsUseTheFirstReceiverThatMeetsConstraints(
        TypeParameterConstraintKind constraint, TypeKind targetKind, bool applicable)
    {
        var owner = Type("Conversions");
        var target = Type("Result", targetKind);
        var method = new SourceMethodSymbol("op_Implicit", target, [], owner, owner, null, [], [], true, MethodKind.Conversion);
        var parameter = new SourceTypeParameterSymbol("T", method, owner, null, [], [], 0, constraint, [], VarianceKind.None);
        method.SetTypeParameters([parameter]);
        method.SetParameters([new SourceParameterSymbol("value", parameter, method, owner, null, [], [])]);
        var methods = _lookup.Candidates(new Services(() => [owner]), _source, target, true);
        if (!applicable)
        {
            Assert.Empty(methods);
            return;
        }

        var constructed = Assert.Single(methods);
        Assert.Same(method, constructed.OriginalDefinition);
        Assert.Same(constraint == TypeParameterConstraintKind.None ? _source : target, Assert.Single(constructed.TypeArguments));
    }

    private MethodSymbol[] Find(Services host, bool complete = true) =>
        _lookup.Candidates(host, _source, _target, complete).ToArray();

    private MethodSymbol Operator(NamedTypeSymbol owner, string name = "op_Implicit", MethodKind kind = MethodKind.Conversion)
    {
        var method = new SourceMethodSymbol(name, _target, [], owner, owner, null, [], [], true, kind);
        method.SetParameters([new SourceParameterSymbol("value", _source, method, owner, null, [], [])]);
        return method;
    }

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind = TypeKind.Class) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);

    private sealed class Services(Func<IEnumerable<NamedTypeSymbol>> containers) : ExtensionConversionServices
    {
        internal int Calls { get; private set; }

        public IEnumerable<NamedTypeSymbol> GetExtensionConversionContainers()
        {
            Calls++;
            return containers();
        }

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Assert.False(includeUserDefined);
            return ReferenceEquals(source, destination) ? new Conversion(isImplicit: true, isIdentity: true) : Conversion.None;
        }
    }
}
