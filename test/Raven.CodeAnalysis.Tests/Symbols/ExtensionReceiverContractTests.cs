using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Extensions = Raven.CodeAnalysis.SymbolExtensions;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ExtensionReceiverContractTests
{
    internal interface LazyMethod : MethodSymbol, IMethodParameterInfo { }

    [Theory]
    [InlineData(ExtensionMemberKind.None)]
    [InlineData(ExtensionMemberKind.Static)]
    [InlineData(ExtensionMemberKind.Instance)]
    public void PublicPropertiesClassifyMethodsAndProperties(ExtensionMemberKind expected)
    {
        var receiver = expected == ExtensionMemberKind.None ? null : Type("Receiver");
        var owner = Provider(receiver);
        var method = Method(owner, receiver: expected == ExtensionMemberKind.Instance ? receiver : null);
        var property = Property(owner, method);

        Assert.Equal(expected, method.ExtensionMemberKind);
        Assert.Equal(expected, property.ExtensionMemberKind);
        Assert.Equal(expected == ExtensionMemberKind.Instance, method.IsInstanceExtensionMember);
        Assert.Equal(expected == ExtensionMemberKind.Instance, property.IsInstanceExtensionMember);
        Assert.Equal(expected == ExtensionMemberKind.Static, method.IsStaticExtensionMember);
        Assert.Equal(expected == ExtensionMemberKind.Static, property.IsStaticExtensionMember);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void PublicTypePropertyRecognizesContainerAndMemberReceivers(bool container, bool members)
    {
        var owner = Make<ProviderType>(SymbolKind.Type, "Owner", TypeKind.Class);
        Set(owner, "get_ExtensionReceiverType", container ? Type("Receiver") : null);
        Set(owner, "get_HasMemberLevelExtensions", members);
        Assert.Equal(container || members, owner.HasStaticExtensionMembers);
    }

    [Theory]
    [InlineData(MethodKind.Ordinary, true)]
    [InlineData(MethodKind.Conversion, false)]
    [InlineData(MethodKind.UserDefinedOperator, false)]
    public void ExplicitReceiverUsesOneProviderQuery(MethodKind kind, bool extension)
    {
        var receiver = Type("Receiver");
        var method = Lazy(null, receiver);
        Set(method, "get_MethodKind", kind);
        Set(method, "get_IsExtensionMethod", extension);
        Assert.Same(receiver, Extensions.GetExtensionReceiverType(method));
    }

    [Theory]
    [InlineData(true, ExtensionMemberKind.Instance)]
    [InlineData(false, ExtensionMemberKind.Static)]
    public void ReceiverAndParameterAreReadOncePerClassification(bool same, ExtensionMemberKind expected)
    {
        var receiver = Type("Receiver");
        var owner = Provider(receiver);
        ((IdentityProxy)(object)owner).ReadOnce.Add("GetExtensionReceiverType");
        var method = Lazy(owner, same ? receiver : Type("Other"));
        Assert.Equal(expected, Extensions.GetExtensionMemberKind(method));
    }

    [Theory]
    [InlineData(0, ExtensionMemberKind.Static)]
    [InlineData(1, ExtensionMemberKind.None)]
    [InlineData(-1, ExtensionMemberKind.None)]
    public void UnknownParameterTypeIsNotEvidenceOfStaticMembership(int count, ExtensionMemberKind expected)
    {
        var method = Lazy(Provider(Type("Receiver")), null);
        Set(method, "TryGetParameterCount", (Func<object?[]?, object?>)(args =>
        {
            args![0] = count;
            return count >= 0;
        }));
        Assert.Equal(expected, Extensions.GetExtensionMemberKind(method));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OrdinaryMethodResolvesProviderOnceEvenWithoutReceiver(bool hasReceiver)
    {
        var owner = Provider(hasReceiver ? Type("Receiver") : null);
        ((IdentityProxy)(object)owner).ReadOnce.Add("GetExtensionReceiverType");
        Assert.Equal(hasReceiver ? ExtensionMemberKind.Static : ExtensionMemberKind.None,
            Extensions.GetExtensionMemberKind(Method(owner)));
    }

    [Theory]
    [InlineData(true, ExtensionMemberKind.Instance)]
    [InlineData(false, ExtensionMemberKind.Static)]
    public void PropertyReusesAccessorClassification(bool same, ExtensionMemberKind expected)
    {
        var receiver = Type("Receiver");
        var owner = Provider(receiver);
        ((IdentityProxy)(object)owner).ReadOnce.Add("GetExtensionReceiverType");
        var accessor = Lazy(owner, same ? receiver : Type("Other"));
        Assert.Equal(expected, Extensions.GetExtensionMemberKind(Property(owner, accessor)));
    }

    [Fact]
    public void UnavailableAccessorSignatureDoesNotBecomeAStaticProperty()
    {
        var receiver = Type("Receiver");
        var owner = Provider(receiver);
        var accessor = Lazy(owner, null);
        Set(accessor, "TryGetParameterCount", (Func<object?[]?, object?>)(args =>
        {
            args![0] = 1;
            return true;
        }));
        Assert.Equal(ExtensionMemberKind.None, Extensions.GetExtensionMemberKind(Property(owner, accessor)));
    }

    [Fact]
    public void PropertyStillChecksSetterWhenGetterHasNoReceiver()
    {
        var owner = Type("Owner");
        var getter = Method(null);
        var setter = Method(null, extension: true, receiver: Type("Receiver"));
        Assert.Equal(ExtensionMemberKind.Static, Extensions.GetExtensionMemberKind(Property(owner, getter, setter)));
    }

    [Fact]
    public void MaterializedSignatureIsReadOnce()
    {
        var receiver = Type("Receiver");
        var method = Method(Provider(receiver), receiver: receiver);
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        Assert.Equal(ExtensionMemberKind.Instance, Extensions.GetExtensionMemberKind(method));
    }

    private static LazyMethod Lazy(NamedTypeSymbol? owner, TypeSymbol? parameter)
    {
        var method = Make<LazyMethod>(SymbolKind.Method, "Method");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_IsExtensionMethod", false);
        Set(method, "TryGetParameterType", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal(0, args![0]);
            args[1] = parameter;
            return parameter is not null;
        }));
        ((IdentityProxy)(object)method).ReadOnce.Add("TryGetParameterType");
        return method;
    }

    [Theory]
    [InlineData(MethodKind.Ordinary, true)]
    [InlineData(MethodKind.Conversion, false)]
    [InlineData(MethodKind.UserDefinedOperator, false)]
    public void ReceiverParameterTakesPrecedence(MethodKind kind, bool extension)
    {
        var receiver = Type("Receiver");
        var method = Method(null, kind, extension, receiver);
        Assert.Same(receiver, Extensions.GetExtensionReceiverType(method));
        Assert.Same(receiver, Extensions.GetExtensionReceiverType((Symbol)method));
        Assert.Equal(ExtensionMemberKind.Instance, Extensions.GetExtensionMemberKind(method));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void StaticOperatorUsesDeclaredReceiverRegardlessOfFirstOperand(bool same)
    {
        var receiver = Type("Receiver");
        var method = Method(Provider(receiver), MethodKind.UserDefinedOperator, receiver: same ? receiver : Type("Other"));
        Set(method, "get_IsStatic", true);

        Assert.Same(receiver, Extensions.GetExtensionReceiverType(method));
        Assert.Equal(ExtensionMemberKind.Static, Extensions.GetExtensionMemberKind(method));
    }

    [Fact]
    public void DefinitionProviderReceivesConstructedMemberContext()
    {
        var receiver = Type("Receiver");
        var owner = Provider(receiver);
        var definition = Method(owner);
        var method = Method(Provider(Type("Other")));
        Set(method, "get_OriginalDefinition", definition);
        Symbol? resolved = null;
        Set(owner, "GetExtensionReceiverType", (Func<object?[]?, object?>)(args => { resolved = (Symbol)args![0]!; return receiver; }));
        Assert.Same(receiver, Extensions.GetExtensionReceiverType(method));
        Assert.Same(method, resolved);
        Assert.Equal(ExtensionMemberKind.Static, Extensions.GetExtensionMemberKind(method));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CurrentOwnerProviderIsUsedWithoutDefinitionProvider(bool missingDefinition)
    {
        var receiver = Type("Receiver");
        var method = Method(Provider(receiver));
        Set(method, "get_OriginalDefinition", missingDefinition ? null : Method(Type("Plain")));
        Assert.Same(receiver, Extensions.GetExtensionReceiverType(method));
    }

    [Fact]
    public void PropertyPrefersGetterThenSetterThenContainer()
    {
        var getterReceiver = Type("Getter");
        var setterReceiver = Type("Setter");
        var containerReceiver = Type("Container");
        var owner = Make<ProviderType>(SymbolKind.Type, "Owner", TypeKind.Class);
        Set(owner, "get_ExtensionReceiverType", containerReceiver);
        var getter = Method(null, extension: true, receiver: getterReceiver);
        var setter = Method(null, extension: true, receiver: setterReceiver);
        var property = Property(owner, getter, setter);
        Assert.Same(getterReceiver, Extensions.GetExtensionReceiverType(property));
        Set(property, "get_GetMethod", null);
        Assert.Same(setterReceiver, Extensions.GetExtensionReceiverType(property));
        Set(property, "get_SetMethod", null);
        Assert.Same(containerReceiver, Extensions.GetExtensionReceiverType(property));
        Assert.Same(containerReceiver, Extensions.GetExtensionReceiverType((Symbol)property));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PropertyProviderReceivesOriginalMember(bool hasReceiver)
    {
        var receiver = hasReceiver ? Type("Receiver") : null;
        var owner = Provider(receiver);
        var property = Property(owner);
        Set(owner, "GetExtensionReceiverType", (Func<object?[]?, object?>)(args => { Assert.Same(property, args![0]); return receiver; }));
        Assert.Same(receiver, Extensions.GetExtensionReceiverType(property));
    }

    [Fact]
    public void SourceContainerMapsItsParametersToMethodParameters()
    {
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Source");
        var owner = new SourceNamedTypeSymbol("Extensions", null, TypeKind.Class, assembly, null, null, [], [], addAsMember: false);
        var containerParameter = Parameter("T", 0);
        var methodParameter = Parameter("U", 0);
        owner.MarkAsExtensionContainer();
        owner.SetExtensionReceiverType(containerParameter);
        owner.SetTypeParameters([containerParameter]);
        var method = Method(owner);
        Set(method, "get_TypeParameters", ImmutableArray.Create(methodParameter));
        Assert.Same(methodParameter, Extensions.GetExtensionReceiverType(method));
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Assert.Same(containerParameter, Extensions.GetExtensionReceiverType(method));
        Assert.Same(containerParameter, Extensions.GetExtensionReceiverType((NamedTypeSymbol)owner));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ProjectionHidesReceiverAndPreservesAdapterIdentity(bool instance)
    {
        var receiver = Type("Receiver");
        var adapter = Method(instance ? null : Provider(receiver), extension: instance, receiver: instance ? receiver : null);
        Set(adapter, "get_DeclaredAccessibility", Accessibility.Public);
        Set(adapter, "get_ReturnType", receiver);
        Set(adapter, "get_IsUnsafe", false);
        var projected = new ProjectedMethodSymbol(receiver, adapter);
        Assert.Null(Extensions.GetExtensionReceiverType(projected));
        Assert.Equal(ExtensionMemberKind.None, Extensions.GetExtensionMemberKind(projected));
        Assert.Equal(!instance, projected.IsStatic);
        Assert.Empty(projected.Parameters);
        Assert.Same(adapter, projected.AdapterMethod);
        Assert.Same(adapter, projected.UnderlyingSymbol);
        Assert.Same(receiver, projected.ContainingType);
        Assert.Same(receiver, projected.ReturnType);
        Assert.Same(projected, projected.Construct());
        Assert.Throws<InvalidOperationException>(() => projected.Construct(receiver));
    }

    [Fact]
    public void UnrelatedSymbolsHaveNoReceiver()
    {
        Assert.Null(Extensions.GetExtensionReceiverType((Symbol)Make<FieldSymbol>(SymbolKind.Field, "Field")));
        Assert.Null(Extensions.GetExtensionReceiverType(Type("Plain")));
        Assert.Equal(ExtensionMemberKind.None, Extensions.GetExtensionMemberKind(Method(null)));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SourcePropertyReceiverIsAuthoritativeEvenWhenAbsent(bool hasReceiver)
    {
        var receiver = Type("Receiver");
        var owner = Make<ProviderType>(SymbolKind.Type, "Owner", TypeKind.Class);
        Set(owner, "get_ExtensionReceiverType", receiver);
        var property = new SourcePropertySymbol("Property", receiver, owner, owner, null, [], []);
        property.MarkDeclaredInExtension(hasReceiver ? receiver : null);
        Assert.Same(hasReceiver ? receiver : null, Extensions.GetExtensionReceiverType(property));
    }

    [Fact]
    public void ProjectionPreservesNonReceiverParametersAndDelegatedMetadata()
    {
        var receiver = Type("Receiver");
        var adapter = Method(null, extension: true, receiver: receiver);
        var argument = Make<ParameterSymbol>(SymbolKind.Parameter, "argument");
        Set(adapter, "get_Parameters", adapter.Parameters.Add(argument));
        Set(adapter, "get_DeclaredAccessibility", Accessibility.Internal);
        Set(adapter, "get_IsUnsafe", true);
        Set(adapter, "GetDocumentationComment", null);
        Set(adapter, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var projected = new ProjectedMethodSymbol(receiver, adapter);
        Assert.Same(argument, Assert.Single(projected.Parameters));
        Assert.Equal(adapter.Name, projected.Name);
        Assert.Equal(adapter.MetadataName, projected.MetadataName);
        Assert.Equal(Accessibility.Internal, projected.DeclaredAccessibility);
        Assert.True(projected.IsUnsafe);
        Assert.Null(projected.GetDocumentationComment());
        Assert.Empty(projected.GetReturnTypeAttributes());
        Assert.Equal(2, adapter.Parameters.Length);
    }

    internal interface ReceiverProvider : NamedTypeSymbol, IExtensionReceiverResolver { }
    internal interface ProviderType : NamedTypeSymbol, IExtensionTypeInfo { }

    private static NamedTypeSymbol Type(string name) => Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);

    private static ReceiverProvider Provider(TypeSymbol? receiver)
    {
        var owner = Make<ReceiverProvider>(SymbolKind.Type, "Provider", TypeKind.Class);
        Set(owner, "GetExtensionReceiverType", (Func<object?[]?, object?>)(_ => receiver));
        return owner;
    }

    private static MethodSymbol Method(NamedTypeSymbol? owner, MethodKind kind = MethodKind.Ordinary, bool extension = false, TypeSymbol? receiver = null)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_MethodKind", kind);
        Set(method, "get_IsExtensionMethod", extension);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        var parameters = ImmutableArray<ParameterSymbol>.Empty;
        if (receiver is not null)
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "self");
            Set(parameter, "get_Type", receiver);
            parameters = [parameter];
        }
        Set(method, "get_Parameters", parameters);
        return method;
    }

    private static PropertySymbol Property(NamedTypeSymbol owner, MethodSymbol? getter = null, MethodSymbol? setter = null)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, "Property");
        Set(property, "get_ContainingType", owner);
        Set(property, "get_GetMethod", getter);
        Set(property, "get_SetMethod", setter);
        return property;
    }
}
