using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class RuntimeTypeParameterKeyContractTests
{
    [Theory]
    [InlineData(TypeParameterOwnerKind.Type)]
    [InlineData(TypeParameterOwnerKind.Method)]
    public void ParameterNamesDoNotChangeSlotValueEquality(TypeParameterOwnerKind kind)
    {
        var first = RuntimeTypeParameterKey.Create(Parameter("T", kind, 0));
        var renamed = RuntimeTypeParameterKey.Create(Parameter("Renamed", kind, 0));
        Assert.Equal(first, renamed);
        Assert.True(first.Equals((object)renamed));
        Assert.Equal(first.GetHashCode(), renamed.GetHashCode());
        var slots = new Dictionary<RuntimeTypeParameterKey, string> { [first] = "slot" };
        Assert.Equal("slot", slots[renamed]);
        Assert.Null(first.MethodOwnerIdentity);
        Assert.Null(first.TypeOwnerIdentity);
    }

    [Fact]
    public void OwnerKindOrdinalAndOwnerIdentityDistinguishSlots()
    {
        var type = Owner("Example.First");
        var parameter = Parameter("T", TypeParameterOwnerKind.Type, 0, type);
        var key = RuntimeTypeParameterKey.Create(parameter);
        Assert.NotEqual(key, RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 1, type)));
        Assert.NotEqual(key, RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Method, 0)));
        Assert.NotEqual(key, RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0, Owner("Example.Second"))));
        Assert.NotEqual(key, RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0)));
    }

    [Fact]
    public void OriginalParameterAndWrappedOwnerNormalizeToTheDefinition()
    {
        var owner = Owner("Example.Owner");
        var wrapper = Owner("Example.Wrapper");
        MetadataSymbolFixture.Set(wrapper, "get_UnderlyingSymbol", owner);
        var original = Parameter("T", TypeParameterOwnerKind.Type, 0, owner);
        var substituted = Parameter("Substituted", TypeParameterOwnerKind.Method, 3);
        MetadataSymbolFixture.Set(substituted, "get_OriginalDefinition", original);
        var expected = RuntimeTypeParameterKey.Create(original);
        Assert.Equal(expected, RuntimeTypeParameterKey.Create(substituted));
        Assert.Equal(expected, RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0, wrapper)));
    }

    [Fact]
    public void WrappedMethodOwnerNormalizesWithoutChangingItsSlot()
    {
        var method = Method("Map");
        var wrapper = Method("Wrapped");
        MetadataSymbolFixture.Set(wrapper, "get_UnderlyingSymbol", method);
        var first = Parameter("T", TypeParameterOwnerKind.Method, 0);
        var second = Parameter("T", TypeParameterOwnerKind.Method, 0);
        MetadataSymbolFixture.Set(first, "get_DeclaringMethodParameterOwner", method);
        MetadataSymbolFixture.Set(second, "get_DeclaringMethodParameterOwner", wrapper);
        Assert.Equal(RuntimeTypeParameterKey.Create(first), RuntimeTypeParameterKey.Create(second));
        MetadataSymbolFixture.Set(second, "get_DeclaringMethodParameterOwner", Method("Other"));
        Assert.NotEqual(RuntimeTypeParameterKey.Create(first), RuntimeTypeParameterKey.Create(second));
    }

    [Fact]
    public void ValueOperatorsAndPrivateConstructionPreserveKeySemantics()
    {
        var first = RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0));
        var renamed = RuntimeTypeParameterKey.Create(Parameter("Renamed", TypeParameterOwnerKind.Type, 0));
        var different = RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 1));
        Assert.True(first == renamed);
        Assert.False(first != renamed);
        Assert.True(first != different);
        Assert.Empty(typeof(RuntimeTypeParameterKey).GetConstructors());
        Assert.Contains(typeof(RuntimeTypeParameterKey).CustomAttributes,
            attribute => attribute.AttributeType == typeof(System.Runtime.CompilerServices.IsReadOnlyAttribute));
    }

    [Fact]
    public void UnknownOwnerKindRetainsOrdinalWithoutInventingAnOwner()
    {
        var key = RuntimeTypeParameterKey.Create(Parameter("T", (TypeParameterOwnerKind)123, 2));
        Assert.Equal((TypeParameterOwnerKind)123, key.OwnerKind);
        Assert.Equal(2, key.Ordinal);
        Assert.Null(key.MethodOwnerIdentity);
        Assert.Null(key.TypeOwnerIdentity);
    }

    [Fact]
    public void GenericSlotsHaveReadonlyValueSemantics()
    {
        var first = new GenericSlot(true, 1);
        var equal = new GenericSlot(true, 1);
        Assert.Equal(first, equal);
        Assert.True(first == equal);
        Assert.True(first != new GenericSlot(false, 1));
        Assert.True(first != new GenericSlot(true, 2));
        Assert.Equal(first.GetHashCode(), equal.GetHashCode());
        Assert.True(typeof(GenericSlot).IsValueType);
        Assert.Contains(typeof(GenericSlot).CustomAttributes,
            attribute => attribute.AttributeType == typeof(System.Runtime.CompilerServices.IsReadOnlyAttribute));
    }

    [Fact]
    public void ProxyCopyRetainsMethodAndOriginalAliasSnapshot()
    {
        var method = Method("Map");
        var key = RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Method, 0));
        var aliases = ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot>.Empty;
        var original = new MetadataMethodProxy(method, aliases);
        var slot = new GenericSlot(true, 1);
        var copy = original with { Aliases = aliases.SetItem(key, slot) };
        Assert.Same(method, copy.Method);
        Assert.Same(aliases, original.Aliases);
        Assert.Empty(original.Aliases);
        Assert.Equal(slot, copy.Aliases[key]);
        Assert.NotEqual(original, copy);
        Assert.False(typeof(MetadataMethodProxy).IsValueType);
        Assert.True(typeof(MetadataMethodProxy).IsSealed);
        Assert.False(typeof(MetadataMethodProxy).IsAbstract);
    }

    private static TypeParameterSymbol Parameter(string name, TypeParameterOwnerKind kind, int ordinal, NamedTypeSymbol? owner = null)
    {
        var parameter = MetadataSymbolFixture.Parameter(name, ordinal);
        MetadataSymbolFixture.Set(parameter, "get_OwnerKind", kind);
        MetadataSymbolFixture.Set(parameter, "get_DeclaringTypeParameterOwner", owner);
        MetadataSymbolFixture.Set(parameter, "get_DeclaringMethodParameterOwner", null);
        return parameter;
    }

    private static NamedTypeSymbol Owner(string name)
    {
        var owner = MetadataSymbolFixture.Named("Example", name);
        MetadataSymbolFixture.Set(owner, "get_UnderlyingSymbol", null);
        return owner;
    }

    private static MethodSymbol Method(string name)
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, name);
        MetadataSymbolFixture.Set(method, "get_UnderlyingSymbol", null);
        MetadataSymbolFixture.Set(method, "get_ContainingType", Owner("Example.Owner"));
        MetadataSymbolFixture.Set(method, "get_Arity", 1);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        return method;
    }
}
