using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionScopeDiscoveryTests
{
    [Theory]
    [InlineData(0, true)]
    [InlineData(1, false)]
    [InlineData(-1, false)]
    public void StaticPropertyDiscoveryRequiresClassifiableAccessor(int parameterCount, bool expected)
    {
        var owner = Make<ExtensionType>(SymbolKind.Type, "Container", TypeKind.Class);
        Set(owner, "get_ExtensionReceiverType", Named("Lib", "Example.Widget"));
        var getter = Make<ExtensionReceiverApplicabilityTests.Provider>(SymbolKind.Method, "Getter");
        Set(getter, "get_MethodKind", MethodKind.Ordinary);
        Set(getter, "get_IsExtensionMethod", false);
        Set(getter, "get_ContainingType", owner);
        Set(getter, "TryGetParameterType", (Func<object?[]?, object?>)(args =>
        {
            args![1] = null;
            return false;
        }));
        Set(getter, "TryGetParameterCount", (Func<object?[]?, object?>)(args =>
        {
            args![0] = parameterCount;
            return parameterCount >= 0;
        }));
        var property = Member(owner, ExtensionMemberKinds.StaticProperties, "Read");
        Set(property, "get_GetMethod", getter);
        Set(owner, "GetMembers", ImmutableArray.Create(property));
        var results = ExtensionScopeDiscovery.Enumerate(new Services(), owner, "Read", false, ExtensionMemberKinds.StaticProperties);
        if (expected)
            Assert.Same(property, Assert.Single(results));
        else
            Assert.Empty(results);
    }

    [Theory]
    [InlineData(ExtensionMemberKinds.InstanceMethods)]
    [InlineData(ExtensionMemberKinds.StaticMethods)]
    [InlineData(ExtensionMemberKinds.InstanceProperties)]
    [InlineData(ExtensionMemberKinds.StaticProperties)]
    public void OrdinaryOuterTypesDoNotHideNestedMembers(ExtensionMemberKinds kind)
    {
        var inner = Make<ExtensionType>(SymbolKind.Type, "Container", TypeKind.Class);
        Set(inner, "get_ExtensionReceiverType", Named("Lib", "Example.Widget"));
        var member = Member(inner, kind, "ReadAll");
        Set(inner, "GetMembers", ImmutableArray.Create(member));
        var outer = Named("Lib", "Example.Outer");
        Set(outer, "GetMembers", new Func<object?[]?, object?>(args =>
        {
            Assert.Empty(args!);
            return ImmutableArray.Create<Symbol>(inner);
        }));

        foreach (var (name, partial) in new (string?, bool)[] { ("ReadAll", false), ("Read", true), (null, false), ("", false) })
            Assert.Same(member, Assert.Single(ExtensionScopeDiscovery.Enumerate(new Services(), outer, name, partial, kind)));

        Assert.Empty(ExtensionScopeDiscovery.Enumerate(new Services(), outer, "Read", false, kind));
        Assert.Empty(ExtensionScopeDiscovery.Enumerate(new Services(), outer, "read", true, kind));
    }

    [Fact]
    public void ExactMetadataMethodLookupUsesOnlyIndexedContainers()
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imported");
        var type = Make<NestedProvider>(SymbolKind.Type, "Container", TypeKind.Class);
        var member = Member(type, ExtensionMemberKinds.InstanceMethods, "Read");
        Set(type, "GetMembers", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal("Read", Assert.Single(args!));
            return ImmutableArray.Create(member);
        }));
        var services = new Services { Containers = [type] };
        var results = ExtensionScopeDiscovery.Enumerate(services, scope, "Read", false, ExtensionMemberKinds.InstanceMethods);
        Assert.Null(services.Declared);
        Assert.Same(member, Assert.Single(results));
        Assert.Same(scope, services.Declared);
        Assert.Equal(1, services.IndexQueries);
    }

    [Fact]
    public void PrefixVisitsDirectMembersBeforeNestedTypesAndSkipsChildNamespaces()
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Imported");
        var child = Make<NamespaceSymbol>(SymbolKind.Namespace, "Child");
        var outer = Named("Lib", "Example.Outer");
        var inner = Named("Lib", "Example.Inner");
        var direct = Member(outer, ExtensionMemberKinds.InstanceMethods, "ReadDirect");
        var nested = Member(inner, ExtensionMemberKinds.InstanceMethods, "ReadNested");
        var unrelated = Make<MethodSymbol>(SymbolKind.Method, "Other");
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(child, outer));
        Set(outer, "GetMembers", ImmutableArray.Create<Symbol>(inner, unrelated, direct));
        Set(inner, "GetMembers", ImmutableArray.Create(nested));
        var services = new Services();
        Assert.Collection(ExtensionScopeDiscovery.Enumerate(services, scope, "Read", true, ExtensionMemberKinds.InstanceMethods),
            symbol => Assert.Same(direct, symbol), symbol => Assert.Same(nested, symbol));
        Assert.Same(scope, services.Declared);
        Assert.Equal(0, services.IndexQueries);
    }

    [Fact]
    public void MetadataProviderCanDiscoverNestedStaticExtensionsWithoutLoadingOuterMembers()
    {
        var outer = Make<NestedProvider>(SymbolKind.Type, "Outer", TypeKind.Class);
        var inner = Make<ExtensionType>(SymbolKind.Type, "Inner", TypeKind.Class);
        Set(inner, "get_ExtensionReceiverType", Named("Lib", "Example.Widget"));
        var member = Member(inner, ExtensionMemberKinds.StaticMethods, "Read");
        Set(inner, "GetMembers", ImmutableArray.Create(member));
        Set(outer, "GetNestedTypesForDiscovery", new NamedTypeSymbol[] { inner });
        Assert.Same(member, Assert.Single(ExtensionScopeDiscovery.Enumerate(
            new Services(), outer, "Read", false, ExtensionMemberKinds.StaticMethods)));
    }

    internal interface ExtensionType : NamedTypeSymbol, IExtensionTypeInfo { }

    internal interface NestedProvider : NamedTypeSymbol, INestedTypeDiscovery { }

    private static Symbol Member(NamedTypeSymbol container, ExtensionMemberKinds kind, string name)
    {
        if (kind is ExtensionMemberKinds.InstanceMethods or ExtensionMemberKinds.StaticMethods)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_IsExtensionMethod", kind == ExtensionMemberKinds.InstanceMethods);
            Set(method, "get_IsStatic", true);
            Set(method, "get_MethodKind", MethodKind.Ordinary);
            Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(method, "get_ContainingType", container);
            return method;
        }

        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        Set(property, "get_IsExtensionProperty", kind == ExtensionMemberKinds.InstanceProperties);
        Set(property, "get_IsStatic", kind == ExtensionMemberKinds.StaticProperties);
        Set(property, "get_GetMethod", null);
        Set(property, "get_SetMethod", null);
        Set(property, "get_ContainingType", container);
        return property;
    }

    private sealed class Services : ExtensionScopeServices
    {
        public NamespaceSymbol? Declared { get; private set; }
        public ImmutableArray<NamedTypeSymbol> Containers { get; init; } = [];
        public int IndexQueries { get; private set; }
        public bool IsSourceNamespaceLookupDeclarationCompletionSuppressed => false;

        public void EnsureSourceExtensionScopeDeclared(NamespaceSymbol scope) => Declared = scope;

        public ImmutableArray<NamedTypeSymbol> GetExtensionContainers(NamespaceSymbol scope, string name, ExtensionMemberKinds kind)
        {
            Assert.Same(Declared, scope);
            Assert.Equal("Read", name);
            Assert.Equal(ExtensionMemberKinds.InstanceMethods, kind);
            IndexQueries++;
            return Containers;
        }
    }
}
