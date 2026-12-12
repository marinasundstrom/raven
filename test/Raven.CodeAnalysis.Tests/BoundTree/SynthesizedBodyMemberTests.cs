using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyMemberTests
{
    [Fact]
    public void InstanceCallSkipsStaticGenericAndByRefOverloads()
    {
        var type = Type();
        var expected = Method(type);
        var owner = Owner(Method(type, isStatic: true), Method(type, generic: true),
            Method(type, refKind: RefKind.Ref), Method(null), expected, Method(type));

        Assert.Same(expected, SynthesizedMethodBodyFactory.ResolveInstanceMethod(owner, "Read", [type]));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NullableReferenceAnnotationsDoNotChangeTheRuntimeSignature(bool annotatedParameter)
    {
        var type = Type();
        var annotated = new NullableTypeSymbol(type, null, null, null, [], NullableAbiProjection.AnnotatedUnderlyingType);
        var expected = Method(annotatedParameter ? annotated : type);
        var owner = Owner(expected);
        Assert.Same(expected, SynthesizedMethodBodyFactory.ResolveInstanceMethod(owner, "Read",
            [annotatedParameter ? type : annotated]));
    }

    [Fact]
    public void GetterLookupSkipsIndexersAndUsesTheRequestedReceiverKind()
    {
        var instance = Method(null);
        var shared = Method(null, isStatic: true);
        var parent = Owner(Property(instance));
        var owner = Owner(Property(null), Property(Method(Type())), Property(shared));
        Set(owner, "get_BaseType", parent);

        Assert.Same(instance, SynthesizedMethodBodyFactory.ResolvePropertyGetter(owner, "Value"));
        Assert.Same(shared, SynthesizedMethodBodyFactory.ResolvePropertyGetter(owner, "Value", isStatic: true));
        Assert.Null(SynthesizedMethodBodyFactory.TryResolvePropertyGetter(parent, "Value", isStatic: true));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AccessorTakesAnAddressOnlyForAValueReceiver(bool valueType)
    {
        var owner = Type();
        Set(owner, "get_IsValueType", valueType);
        var getter = Method(null);
        Set(getter, "get_ReturnType", owner);
        Set(getter, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var property = new SourcePropertySymbol("Value", owner, owner, owner, null, [], []);
        property.SetAccessors(getter, null);
        var receiver = new BoundSelfExpression(owner);

        var access = Assert.IsType<BoundInvocationExpression>(
            SynthesizedMethodBodyFactory.CreatePropertyGetterAccess(receiver, property));
        Assert.Same(receiver, access.Receiver);
        Assert.Same(getter, access.Method);
        Assert.Equal(valueType, access.RequiresReceiverAddress);
        Assert.Empty(access.Arguments);
    }

    [Fact]
    public void FieldOnlyPropertyReadsStorageWithoutAnAccessor()
    {
        var owner = Type();
        var property = new SourcePropertySymbol("Value", owner, owner, owner, null, [], []);
        var field = new SourceFieldSymbol("storage", owner, false, false, false, null, owner, owner, null, [], []);
        property.SetBackingField(field);
        property.MarkEmitAsFieldOnly();
        var receiver = new BoundSelfExpression(owner);
        var access = Assert.IsType<BoundFieldAccess>(
            SynthesizedMethodBodyFactory.CreatePropertyGetterAccess(receiver, property));
        Assert.Same(receiver, access.Receiver);
        Assert.Same(field, access.Field);
    }

    private static NamedTypeSymbol Type()
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Item", TypeKind.Class);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsNullable", false);
        Set(type, "get_BaseType", null);
        return type;
    }

    private static NamedTypeSymbol Owner(params Symbol[] members)
    {
        var owner = Type();
        Set(owner, "GetMembers", members.ToImmutableArray());
        return owner;
    }

    private static PropertySymbol Property(MethodSymbol? getter)
    {
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_GetMethod", getter);
        return property;
    }

    private static MethodSymbol Method(TypeSymbol? type, bool isStatic = false, bool generic = false, RefKind refKind = RefKind.None)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_IsGenericMethod", generic);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", refKind);
        Set(method, "get_Parameters", type is null ? ImmutableArray<ParameterSymbol>.Empty : ImmutableArray.Create(parameter));
        return method;
    }
}
