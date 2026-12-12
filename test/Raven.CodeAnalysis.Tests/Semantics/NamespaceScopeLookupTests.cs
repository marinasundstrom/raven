using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class NamespaceScopeLookupTests
{
    private sealed class Services(NamespaceSymbol? current, NameLookup? parent = null, bool suppressed = false)
        : BinderLookupServices
    {
        public NamespaceSymbol? CurrentNamespace => current;
        public NameLookup? ParentLookup => parent;
        public CompilationLookupContractTests.Services Host { get; } = new()
        {
            IsSourceNamespaceLookupDeclarationCompletionSuppressed = suppressed
        };
        public CompilationLookupServices Compilation => Host;
        public CompilationSymbolLookup SymbolLookup => field ??= new(Host);
        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Source");
    }

    private sealed class Parent(NamespaceSymbol scope) : NameLookup
    {
        public NamespaceSymbol CurrentNamespace => scope;
        public TypeSymbol Type { get; } = Named("Reference", "Imported.Item");
        public NamespaceSymbol Namespace { get; } = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imported");
        public TypeSymbol LookupType(string name) => Type;
        public NamespaceSymbol LookupNamespace(string name) => Namespace;
        public IEnumerable<Symbol> LookupSymbols(string name) => [Type];
    }

    private static NamespaceSymbol Scope(string path, NamespaceSymbol? containing = null)
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, path);
        Set(scope, "ToMetadataName", path);
        Set(scope, "get_ContainingNamespace", containing);
        Set(scope, "LookupType", null);
        Set(scope, "LookupNamespace", null);
        return scope;
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DottedLookupIncludesEquivalentBoundaryButNeverCrossesIt(bool local)
    {
        var outer = Make<NamespaceSymbol>(SymbolKind.Namespace, "Unused");
        var boundary = Scope("A.B", outer);
        var parent = new Parent(Scope("A.B"));
        var services = new Services(Scope("A.B.C.D", Scope("A.B.C", boundary)), parent);
        var item = Named("Source", "A.B.Item");
        var child = Scope("A.B.Child", boundary);
        if (local)
        {
            Set(boundary, "LookupType", item);
            Set(boundary, "LookupNamespace", child);
        }

        Assert.Same(local ? item : parent.Type, NamespaceScopeLookup.LookupType(services, "Item"));
        Assert.Same(local ? child : parent.Namespace, NamespaceScopeLookup.LookupNamespace(services, "Child"));
        if (!local)
            Assert.Same(parent.Type, Assert.Single(NamespaceScopeLookup.LookupSymbols(services, "Item")));
    }

    [Fact]
    public void SymbolEnumerationKeepsOnlyTheNearestArityFamily()
    {
        var owner = Scope("A.B");
        var services = new Services(Scope("A.B.C", owner), new Parent(Scope("A")));
        var query = NamespaceScopeLookup.LookupSymbols(services, "Item");
        var first = Named("Source", "A.B.Item");
        var sibling = Named("Source", "A.B.Item");
        Set(first, "get_ContainingNamespace", owner);
        Set(first, "get_UnderlyingSymbol", first);
        Set(sibling, "get_UnderlyingSymbol", sibling);
        Set(sibling, "get_MetadataName", "Item`1");
        Set(owner, "LookupType", first);
        Set(owner, "GetTypeMembers", ImmutableArray.Create(first, sibling));
        Assert.Collection(query, value => Assert.Same(first, value), value => Assert.Same(sibling, value));
    }

    [Fact]
    public void SuppressedSearchDeclaresIndexedTypesWithoutOpeningTheNamespace()
    {
        var current = Make<NamespaceSymbol>(SymbolKind.Namespace, "Unopened");
        var services = new Services(current, suppressed: true);
        services.Host.Indexed = Named("Source", "Unopened.Item");
        var imports = new ImportScopeLookup(services, [], [], new Dictionary<string, IReadOnlyList<AliasSymbol>>());
        Assert.Same(services.Host.Indexed, NamespaceScopeLookup.LookupType(services, "Item"));
        Assert.Same(services.Host.Indexed, imports.LookupType("Item"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AliasesShadowParentEvenForTheOtherSymbolKind(bool typeAlias)
    {
        var services = new Services(null, new Parent(Scope("A")));
        Symbol target = typeAlias ? Named("Lib", "Example.Item") : Scope("Example");
        var alias = AliasSymbolFactory.Create("Local", target);
        var imports = new ImportScopeLookup(services, [], [], new Dictionary<string, IReadOnlyList<AliasSymbol>>
        {
            ["Local"] = [alias]
        });
        Assert.Same(typeAlias ? alias : null, imports.LookupType("Local"));
        Assert.Same(typeAlias ? null : alias, imports.LookupNamespace("Local"));
    }

    [Fact]
    public void CurrentNamespacePrecedesDirectImportsThenOpenScopesThenParent()
    {
        var parent = new Parent(Scope("A"));
        var current = Scope("A.B");
        var services = new Services(current, parent);
        var local = Named("Source", "A.B.Item");
        Set(local, "get_ContainingAssembly", services.Assembly);
        Set(current, "LookupType", local);
        var direct = Named("Lib", "Example.Item`1");
        var open = Scope("Open");
        var nested = Make<TypeSymbol>(SymbolKind.Type, "Item");
        Set(open, "LookupType", nested);
        var types = new List<TypeSymbol> { direct };
        var imports = new ImportScopeLookup(services, [open], types, new Dictionary<string, IReadOnlyList<AliasSymbol>>());

        Assert.Same(local, imports.LookupType("Item"));
        Set(current, "LookupType", null);
        Assert.Same(direct, imports.LookupType("Item"));
        types.Clear();
        Assert.Same(nested, imports.LookupType("Item"));
        Set(open, "LookupType", null);
        Assert.Same(parent.Type, imports.LookupType("Item"));
        Set(open, "LookupNamespace", current);
        Assert.Same(current, imports.LookupNamespace("Child"));
        Set(open, "LookupNamespace", null);
        Assert.Same(parent.Namespace, imports.LookupNamespace("Child"));
    }

    [Theory]
    [InlineData("Item", true)]
    [InlineData("Item`1", true)]
    [InlineData("Ite", false)]
    [InlineData("item", false)]
    [InlineData("Item`2", false)]
    public void DirectTypeImportMatchesExactSimpleOrMetadataName(string name, bool expected)
        => Assert.Equal(expected, ImportScopeLookup.IsImportedTypeName(Named("Lib", "Example.Item`1"), name));
}
