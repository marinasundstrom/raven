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
        var first = CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", kind, 0));
        var renamed = CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("Renamed", kind, 0));
        Assert.Equal(first, renamed);
        Assert.True(first.Equals((object)renamed));
        Assert.Equal(first.GetHashCode(), renamed.GetHashCode());
        var slots = new Dictionary<CodeGenerator.RuntimeTypeParameterKey, string> { [first] = "slot" };
        Assert.Equal("slot", slots[renamed]);
        Assert.Null(first.MethodOwnerIdentity);
        Assert.Null(first.TypeOwnerIdentity);
    }

    [Fact]
    public void OwnerKindOrdinalAndOwnerIdentityDistinguishSlots()
    {
        var type = Owner("Example.First");
        var parameter = Parameter("T", TypeParameterOwnerKind.Type, 0, type);
        var key = CodeGenerator.RuntimeTypeParameterKey.Create(parameter);
        Assert.NotEqual(key, CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 1, type)));
        Assert.NotEqual(key, CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Method, 0)));
        Assert.NotEqual(key, CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0, Owner("Example.Second"))));
        Assert.NotEqual(key, CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0)));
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
        var expected = CodeGenerator.RuntimeTypeParameterKey.Create(original);
        Assert.Equal(expected, CodeGenerator.RuntimeTypeParameterKey.Create(substituted));
        Assert.Equal(expected, CodeGenerator.RuntimeTypeParameterKey.Create(Parameter("T", TypeParameterOwnerKind.Type, 0, wrapper)));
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
        Assert.Equal(CodeGenerator.RuntimeTypeParameterKey.Create(first), CodeGenerator.RuntimeTypeParameterKey.Create(second));
        MetadataSymbolFixture.Set(second, "get_DeclaringMethodParameterOwner", Method("Other"));
        Assert.NotEqual(CodeGenerator.RuntimeTypeParameterKey.Create(first), CodeGenerator.RuntimeTypeParameterKey.Create(second));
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
