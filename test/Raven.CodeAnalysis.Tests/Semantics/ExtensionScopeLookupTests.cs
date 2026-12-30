using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Semantics.ExtensionReceiverApplicabilityTests;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionScopeLookupTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingOrErrorReceiverDoesNotOpenScope(bool error)
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        var services = new LookupServices();
        var receiver = error ? Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error) : null;
        Assert.Empty(ExtensionScopeLookup.Methods(services, scope, null, receiver, false, false));
        Assert.Empty(ExtensionScopeLookup.Properties(services, scope, null, receiver, true, true));
        Assert.Empty(ExtensionScopeLookup.MethodsByName(services, scope, ""));
        Assert.Empty(ExtensionScopeLookup.MethodsByName(services, scope, null));
        Assert.Empty(services.Checked);
    }

    [Fact]
    public void NameLookupIsLazyAndDoesNotRequireAReceiverSignature()
    {
        var hidden = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var visible = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(hidden, "get_IsExtensionMethod", true);
        Set(visible, "get_IsExtensionMethod", true);
        var scope = Named("Lib", "Extensions");
        var services = new LookupServices { Hidden = hidden };
        var results = ExtensionScopeLookup.MethodsByName(services, scope, "Read");
        Assert.Empty(services.Checked);
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(hidden, visible, hidden));
        Assert.Same(visible, results.First());
        Assert.Collection(services.Checked, item => Assert.Same(hidden, item), item => Assert.Same(visible, item));
    }

    [Fact]
    public void InapplicableMembersSkipAccessibilityAndHiddenMembersSkipConstruction()
    {
        var receiver = Reference();
        var wrong = Method(Named("Lib", "Wrong"));
        var variable = Parameter("T", 0);
        Set(variable, "get_ConstraintKind", TypeParameterConstraintKind.None);
        var hidden = Method(variable);
        Set(hidden, "get_TypeParameters", ImmutableArray.Create(variable));
        var visible = Method(variable);
        Set(visible, "get_TypeParameters", ImmutableArray.Create(variable));
        var result = Make<MethodSymbol>(SymbolKind.Method, "Constructed");
        var services = new LookupServices { Hidden = hidden };
        Set(visible, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(visible, services.Checked.Last());
            Assert.Same(receiver, Assert.Single((TypeSymbol[])args![0]!));
            return result;
        }));
        var scope = Named("Lib", "Extensions");
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(wrong, hidden, visible));
        Assert.Same(result, Assert.Single(ExtensionScopeLookup.Methods(services, scope, null, receiver, false, false)));
        Assert.Collection(services.Checked, item => Assert.Same(hidden, item), item => Assert.Same(visible, item));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PropertyLookupPreservesVisibilityAndReceiverKind(bool isStatic)
    {
        var receiver = Reference();
        var scope = Make<Container>(SymbolKind.Type, "Extensions", TypeKind.Class);
        Set(scope, "get_ExtensionReceiverType", receiver);
        var hidden = Property();
        var visible = Property();
        var services = new LookupServices { Hidden = hidden };
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(hidden, visible));
        Assert.Same(visible, Assert.Single(ExtensionScopeLookup.Properties(services, scope, "Val", receiver, true, isStatic)));
        Assert.Collection(services.Checked, item => Assert.Same(hidden, item), item => Assert.Same(visible, item));

        PropertySymbol Property()
        {
            var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
            Set(property, "get_IsExtensionProperty", !isStatic);
            Set(property, "get_IsStatic", isStatic);
            Set(property, "get_ContainingType", scope);
            var getter = Method(receiver);
            Set(getter, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(property, "get_GetMethod", isStatic ? null : getter);
            Set(property, "get_SetMethod", null);
            return property;
        }
    }

    [Fact]
    public void ProjectionAdapterIsExcludedBeforeStaticMethodAccessibility()
    {
        var receiver = Reference();
        var scope = Make<Container>(SymbolKind.Type, "Extensions", TypeKind.Class);
        Set(scope, "get_ExtensionReceiverType", receiver);
        Set(scope, "get_ConstructedFrom", null);
        var adapter = StaticMethod();
        var visible = StaticMethod();
        var attribute = Named("Lib", "FrameworkProjectionAttribute");
        NamespaceSymbol ns = new SourceNamespaceSymbol("", adapter, null, [], []);
        foreach (var part in new[] { "System", "Runtime", "CompilerServices" })
            ns = new SourceNamespaceSymbol(part, ns, ns, [], []);
        Set(attribute, "get_ContainingNamespace", ns);
        Set(adapter, "GetAttributes", ImmutableArray.Create(new AttributeData(attribute, adapter, [], [], null)));
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(adapter, visible));
        var services = new LookupServices();
        Assert.Same(visible, Assert.Single(ExtensionScopeLookup.Methods(services, scope, "Read", receiver, false, true)));
        Assert.Same(visible, Assert.Single(services.Checked));

        MethodSymbol StaticMethod()
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
            Set(method, "get_ContainingType", scope);
            Set(method, "get_IsStatic", true);
            Set(method, "get_IsExtensionMethod", false);
            Set(method, "get_MethodKind", MethodKind.Ordinary);
            Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
            Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(method, "GetAttributes", ImmutableArray<AttributeData>.Empty);
            return method;
        }
    }

    private sealed class LookupServices : Services, ExtensionScopeLookupServices
    {
        public Symbol? Hidden { get; init; }
        public List<Symbol> Checked { get; } = [];
        public bool IsSourceNamespaceLookupDeclarationCompletionSuppressed => false;
        public void EnsureSourceExtensionScopeDeclared(NamespaceSymbol scope) => throw new InvalidOperationException();
        public ImmutableArray<NamedTypeSymbol> GetExtensionContainers(NamespaceSymbol scope, string name, ExtensionMemberKinds kind)
            => throw new InvalidOperationException();

        public bool IsSymbolAccessible(Symbol symbol)
        {
            Checked.Add(symbol);
            return !ReferenceEquals(symbol, Hidden);
        }
    }
}
