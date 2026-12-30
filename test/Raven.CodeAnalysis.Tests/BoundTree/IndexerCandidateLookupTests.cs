using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IndexerCandidateLookupTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReadOnlyRedeclarationHidesSetterBeforeAccessCheck(bool accessible)
    {
        var host = new Services();
        var parent = Contract("Parent");
        var child = Contract("Child", parent);
        var receiver = Contract("Receiver", parent, child);
        var original = Indexer(parent, host.Item, true, true);
        var replacement = Indexer(child, host.Item, true, false);
        Members(parent, original);
        Members(child, replacement);
        if (!accessible)
            host.Hidden = replacement;
        var found = IndexerCandidateLookup.Instance(host, receiver, true, false);
        if (accessible)
            Assert.Same(replacement, Assert.Single(found));
        else
            Assert.Empty(found);
    }

    [Fact]
    public void ConstraintsVisitClassFirstAndPreserveUnrelatedInterfaces()
    {
        var host = new Services();
        var parameter = Parameter("T", 0);
        var baseType = Named("Example", "Example.Base");
        var left = Contract("Left");
        var right = Contract("Right");
        var fromClass = Indexer(baseType, Named("Example", "Example.Key"), true, true);
        var fromLeft = Indexer(left, host.Item, true, true);
        var fromRight = Indexer(right, host.Item, true, true);
        Members(baseType, fromClass);
        Members(left, fromLeft);
        Members(right, fromRight);
        Set(parameter, "get_ConstraintTypes", ImmutableArray.Create<TypeSymbol>(left, baseType, right));
        Set(parameter, "get_AllInterfaces", ImmutableArray.Create(left, right));
        var found = IndexerCandidateLookup.Instance(host, parameter, true, true);
        Assert.Equal(3, found.Count);
        Assert.Same(fromClass, found[0]);
        Assert.Same(fromLeft, found[1]);
        Assert.Same(fromRight, found[2]);
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(true, false, true)]
    [InlineData(true, true, false)]
    public void WriteOnlyIndexerRequiresSimpleAssignment(bool setter, bool getter, bool expected)
    {
        var host = new Services();
        var receiver = Contract("Writer");
        var property = Indexer(receiver, host.Item, false, true);
        Members(receiver, property);
        var found = IndexerCandidateLookup.Instance(host, receiver, setter, getter);
        Assert.Equal(expected, found.Count == 1);
        Assert.Equal(expected, IndexerCandidateLookup.Extension(host, property, setter, getter));
    }

    [Fact]
    public void OrdinarySettersPrecedeReadOnlyFallbackWithoutRescanning()
    {
        var host = new Services();
        var receiver = Contract("Mixed");
        var read = Indexer(receiver, host.Item, true, true);
        host.Hidden = read.SetMethod;
        var write = Indexer(receiver, Named("Example", "Example.Key"), true, true);
        Members(receiver, read, write);
        var found = IndexerCandidateLookup.Instance(host, receiver, true, false);
        Assert.Equal(2, found.Count);
        Assert.Same(write, found[0]);
        Assert.Same(read, found[1]);
        Assert.False(IndexerCandidateLookup.Extension(host, read, true, false));
    }

    private static NamedTypeSymbol Contract(string name, params NamedTypeSymbol[] parents)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Interface);
        Set(type, "get_AllInterfaces", parents.ToImmutableArray());
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }

    private static void Members(TypeSymbol type, params Symbol[] members)
    {
        Set(type, "GetMembers", members.ToImmutableArray());
        ((IdentityProxy)type).ReadOnce.Add("GetMembers");
    }

    private static PropertySymbol Indexer(NamedTypeSymbol owner, TypeSymbol type, bool read, bool write)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "index");
        Set(parameter, "get_Type", type);
        Set(property, "get_ContainingType", owner);
        Set(property, "get_IsIndexer", true);
        Set(property, "get_Parameters", ImmutableArray.Create(parameter));
        Set(property, "get_GetMethod", read ? Make<MethodSymbol>(SymbolKind.Method, "get_Item") : null);
        var setter = Make<MethodSymbol>(SymbolKind.Method, "set_Item");
        Set(setter, "get_MethodKind", MethodKind.PropertySet);
        Set(property, "get_SetMethod", write ? setter : null);
        return property;
    }

    private sealed class Services : IndexerAccessibility
    {
        public TypeSymbol Item { get; } = Named("Example", "Example.Item");
        public Symbol? Hidden { get; set; }
        public bool Accessible(Symbol symbol) => !ReferenceEquals(symbol, Hidden);
    }
}
