using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ImportMemberLookupTests
{
    private sealed class Services : ImportMemberServices
    {
        public NamespaceSymbol? CurrentNamespace { get; init; }
        public NameLookup? ParentLookup { get; init; }
        public CompilationLookupContractTests.Services Host { get; init; } = new();
        public CompilationLookupServices Compilation => Host;
        public CompilationSymbolLookup SymbolLookup => field ??= new(Host);
        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Source");
        public ImmutableArray<Symbol> NamespaceMembers { get; init; } = [];
        public MethodSymbol[] Methods { get; init; } = [];
        public PropertySymbol[] Properties { get; init; } = [];
        public List<TypeSymbol> Receivers { get; } = [];

        public ImmutableArray<Symbol> GetImportedNamespaceMembers(NamespaceSymbol scope, string name)
            => NamespaceMembers;

        public IEnumerable<MethodSymbol> LookupExtensionStaticMethods(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Assert.False(includePartialMatches);
            Receivers.Add(receiverType);
            return Methods;
        }

        public IEnumerable<PropertySymbol> LookupExtensionStaticProperties(string? name, TypeSymbol receiverType, bool includePartialMatches)
        {
            Assert.False(includePartialMatches);
            Receivers.Add(receiverType);
            return Properties;
        }
    }

    private static IEnumerable<Symbol> Lookup(Services services, params NamespaceOrTypeSymbol[] scopes)
        => ImportMemberLookup.LookupSymbols(services, scopes, [], new Dictionary<string, IReadOnlyList<AliasSymbol>>(), "Item");

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RepeatedNamespaceReceiverLookupReusesOnlyDeclaredSourceResults(bool found)
    {
        var services = new Services();
        var host = services.Host;
        var scope = new SourceNamespaceSymbol("Item", host.SourceGlobalNamespace, host.SourceGlobalNamespace, [], []);
        TypeSymbol? Resolve() => ImportMemberLookup.ResolveTypeFromNamespaceName(services, scope);

        Assert.Null(Resolve());
        host.Canonical = found ? Named("Source", "Item") : null;
        host.SourceDeclarationsDeclared = true;
        Assert.Same(host.Canonical, Resolve());
        Assert.Same(host.Canonical, Resolve());
        Assert.Equal(2, host.MetadataNameQueries);

        host.IsSourceNamespaceLookupDeclarationCompletionSuppressed = true;
        host.Imported = Named("Reference", "Item");
        Assert.Same(host.Imported, Resolve());
        host.IsSourceNamespaceLookupDeclarationCompletionSuppressed = false;
        Assert.Same(host.Canonical, Resolve());
        Assert.Equal(2, host.MetadataNameQueries);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TypeScopeFiltersInstanceMembersAndConstructors(bool isStatic)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "Item");
        var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
        var @event = Make<EventSymbol>(SymbolKind.Event, "Item");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Item");
        Set(field, "get_IsConst", false);
        Set(method, "get_IsConstructor", false);
        foreach (var member in new Symbol[] { field, property, @event, method })
        {
            Set(member, "get_IsStatic", isStatic);
            Assert.Equal(isStatic, ImportMemberLookup.IsImportableTypeScopeMember(member));
        }

        Set(field, "get_IsConst", true);
        Set(method, "get_IsConstructor", true);
        Assert.True(ImportMemberLookup.IsImportableTypeScopeMember(field));
        Assert.False(ImportMemberLookup.IsImportableTypeScopeMember(method));
        Assert.True(ImportMemberLookup.IsImportableTypeScopeMember(Named("Lib", "Nested")));
        Assert.False(ImportMemberLookup.IsImportableTypeScopeMember(Make<Symbol>(SymbolKind.Parameter, "Item")));
    }

    [Fact]
    public void TypeScopeReturnsNestedTypesMatchingUnionCasesThenStaticExtensions()
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        var nested = Named("Lib", "Choice.Item");
        var matching = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Item");
        var other = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "item");
        var instance = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(instance, "get_IsStatic", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(other, matching));
        Set(union, "GetMembers", ImmutableArray.Create<Symbol>(instance, nested));
        Set(union, "LookupType", null);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Item");
        var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
        var services = new Services { Methods = [method], Properties = [property] };

        Assert.Collection(Lookup(services, union),
            item => Assert.Same(nested, item),
            item => Assert.Same(matching, item),
            item => Assert.Same(method, item),
            item => Assert.Same(property, item));
        Assert.Collection(services.Receivers, type => Assert.Same(union, type), type => Assert.Same(union, type));
    }

    [Fact]
    public void LocalTypeLeavesUnrelatedNamespacesAndSiblingTypesUnopened()
    {
        var current = Make<NamespaceSymbol>(SymbolKind.Namespace, "Current");
        var local = Make<TypeSymbol>(SymbolKind.Type, "Item", TypeKind.Class);
        Set(local, "get_UnderlyingSymbol", local);
        Set(current, "LookupType", local);
        var unopened = Make<NamespaceSymbol>(SymbolKind.Namespace, "Unrelated");
        var services = new Services { CurrentNamespace = current };

        Assert.Same(local, Lookup(services, unopened).First());
        Assert.Empty(services.Receivers);
    }

    [Fact]
    public void StaticFactoryRemainsVisibleBesideLocalType()
    {
        var current = Make<NamespaceSymbol>(SymbolKind.Namespace, "Current");
        var local = Make<TypeSymbol>(SymbolKind.Type, "Item", TypeKind.Class);
        Set(current, "LookupType", local);
        var container = Make<TypeSymbol>(SymbolKind.Type, "Factories");
        var method = ExtensionLookupContractTests.Method("Item");
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_ReturnType", local);
        Set(local, "get_UnderlyingSymbol", local);
        Set(container, "GetMembers", ImmutableArray.Create<Symbol>(local, method));

        Assert.Same(method, Assert.Single(Lookup(new Services { CurrentNamespace = current }, container)));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NamespaceTypeResolutionUsesTheSelectedMetadataPath(bool suppressed)
    {
        var host = new CompilationLookupContractTests.Services
        {
            IsSourceNamespaceLookupDeclarationCompletionSuppressed = suppressed,
            Imported = Named("Reference", "Example.Item"),
            Canonical = Named("Source", "Example.Item")
        };
        var scope = new SourceNamespaceSymbol("Item", host.SourceGlobalNamespace, host.SourceGlobalNamespace, [], []);
        var services = new Services { Host = host };
        Assert.Same(suppressed ? host.Imported : host.Canonical, ImportMemberLookup.ResolveTypeFromNamespaceName(services, scope));
    }

    [Fact]
    public void NamespaceAndSameNamedTypeContributeBeforeExtensions()
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Tools", TypeKind.Class);
        var host = new CompilationLookupContractTests.Services { Canonical = type };
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Module");
        Set(module, "get_ContainingModule", module);
        Set(module, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Source"));
        var scope = new SourceNamespaceSymbol("Tools", module, host.SourceGlobalNamespace, [], []);
        var function = Make<MethodSymbol>(SymbolKind.Method, "Item");
        var field = Make<FieldSymbol>(SymbolKind.Field, "Item");
        Set(field, "get_IsStatic", true);
        Set(type, "get_IsUnion", false);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(field));
        var extension = Make<PropertySymbol>(SymbolKind.Property, "Item");
        var services = new Services { Host = host, NamespaceMembers = [function], Properties = [extension] };

        Assert.Collection(Lookup(services, scope),
            item => Assert.Same(function, item),
            item => Assert.Same(field, item),
            item => Assert.Same(extension, item));
    }

    [Fact]
    public void AliasWinsWithoutOpeningImports()
    {
        var target = Make<FieldSymbol>(SymbolKind.Field, "Original");
        var alias = AliasSymbolFactory.Create("Item", target);
        var aliases = new Dictionary<string, IReadOnlyList<AliasSymbol>> { ["Item"] = [alias] };
        var unopened = Make<NamespaceSymbol>(SymbolKind.Namespace, "Unrelated");
        var result = ImportMemberLookup.LookupSymbols(new Services(), [unopened], [], aliases, "Item");
        Assert.Same(alias, Assert.Single(result));
    }
}
