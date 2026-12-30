using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionAggregationTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NameSearchKeepsLocalIdentityAndAppendsInheritedOverloads(bool useNamespace)
    {
        var local = Overload(0);
        var direct = Overload(1);
        var inherited = Overload(2);
        var first = Container(local);
        var second = Container(Overload(0), direct);
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        var services = new LocalServices([first, second]);
        var parent = new Parent([Overload(0), Overload(1), inherited]);
        var search = useNamespace
            ? new ExtensionAggregation(services, parent, ns, [], [])
            : new ExtensionAggregation(services, parent, null, [first], [second]);

        Assert.Collection(search.MethodsByName("Read"),
            item => Assert.Same(local, item),
            item => Assert.Same(direct, item),
            item => Assert.Same(inherited, item));
        Assert.Equal(useNamespace ? ns : null, services.Declared);
        Assert.Equal(1, parent.NameCalls);
        Assert.Equal(ExtensionMemberKinds.None, parent.Live | parent.Cached);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ReceiverSearchForwardsKindAndMatchMode(bool isStatic, bool partial)
    {
        var parent = new Parent([]);
        var search = new ExtensionAggregation(new LocalServices([]), parent, null, [], []);
        var name = partial ? "Ma" : null;
        var methods = search.Methods(name, parent.Receiver, partial, isStatic);
        var properties = search.Properties(name, parent.Receiver, partial, isStatic);

        Assert.Same((isStatic ? parent.StaticMethods : parent.InstanceMethods)[0], Assert.Single(methods));
        Assert.Same((isStatic ? parent.StaticProperties : parent.InstanceProperties)[0], Assert.Single(properties));
        Assert.Equal(isStatic
            ? ExtensionMemberKinds.StaticMethods | ExtensionMemberKinds.StaticProperties
            : ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.InstanceProperties, parent.Live);
        Assert.Equal(ExtensionMemberKinds.None, parent.Cached);
    }

    [Fact]
    public void RootWithoutParentRetainsOnlyLocalCandidates()
    {
        var local = Overload(0);
        var search = new ExtensionAggregation(new LocalServices([]), null, null, [], [Container(local)]);
        Assert.Same(local, Assert.Single(search.MethodsByName("Read")));
        Assert.Empty(search.MethodsByName("Other"));
    }

    private static MethodSymbol Overload(int arity)
    {
        var method = ExtensionLookupContractTests.Method("Read");
        Set(method, "get_IsExtensionMethod", true);
        Set(method, "get_Arity", arity);
        return method;
    }

    private static NamedTypeSymbol Container(params Symbol[] members)
    {
        var scope = Named("Lib", "Extensions");
        Set(scope, "GetMembers", members.ToImmutableArray());
        return scope;
    }

    internal sealed class Parent(ImmutableArray<MethodSymbol> methods) : ExtensionLookupContractTests.Services, ExtensionSearch
    {
        public int NameCalls { get; private set; }

        public IEnumerable<MethodSymbol> LookupExtensionMethodsByName(string name)
        {
            Assert.Equal("Read", name);
            NameCalls++;
            return methods;
        }
    }

    internal sealed class LocalServices(ImmutableArray<NamedTypeSymbol> containers)
        : ExtensionReceiverApplicabilityTests.Services, ExtensionScopeLookupServices
    {
        public NamespaceSymbol? Declared { get; private set; }
        public bool IsSourceNamespaceLookupDeclarationCompletionSuppressed => false;
        public void EnsureSourceExtensionScopeDeclared(NamespaceSymbol scope) => Declared = scope;
        public bool IsSymbolAccessible(Symbol symbol) => true;

        public ImmutableArray<NamedTypeSymbol> GetExtensionContainers(NamespaceSymbol scope, string name, ExtensionMemberKinds kind)
        {
            Assert.Same(Declared, scope);
            Assert.Equal("Read", name);
            Assert.Equal(ExtensionMemberKinds.InstanceMethods, kind);
            return containers;
        }
    }
}
