using System.Collections.Immutable;

using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class AsyncCancellationProtocolContractTests
{
    [Theory]
    [InlineData("valid")]
    [InlineData("static")]
    [InlineData("indexer")]
    [InlineData("nonBoolean")]
    [InlineData("noGetter")]
    [InlineData("privateGetter")]
    [InlineData("staticGetter")]
    [InlineData("wrongName")]
    public void CancellationPropertyRequiresTheCompleteProtocol(string shape)
    {
        var member = Property(shape);
        var found = AsyncCancellationProtocol.FindIsCancelled(Owner(member));
        if (shape == "valid") Assert.Same(member, found);
        else Assert.Null(found);
    }

    [Theory]
    [InlineData("valid")]
    [InlineData("unit")]
    [InlineData("static")]
    [InlineData("generic")]
    [InlineData("parameter")]
    [InlineData("valueReturn")]
    [InlineData("private")]
    [InlineData("wrongName")]
    public void CancellationSetterRequiresTheCompleteProtocol(string shape)
    {
        var member = Method(shape);
        var found = AsyncCancellationProtocol.FindSetCancelled(Owner(member));
        if (shape is "valid" or "unit") Assert.Same(member, found);
        else Assert.Null(found);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingOrAmbiguousProtocolIsRejected(bool duplicate)
    {
        var owner = duplicate ? Owner(Property("valid"), Property("valid"), Method("valid"), Method("valid")) : Owner();
        Assert.Null(AsyncCancellationProtocol.FindIsCancelled(owner));
        Assert.Null(AsyncCancellationProtocol.FindSetCancelled(owner));
    }

    [Fact]
    public void IneligibleMembersDoNotMakeAnEligibleMemberAmbiguous()
    {
        var property = Property("valid");
        var method = Method("unit");
        var owner = Owner(Property("static"), property, Property("noGetter"), Method("private"), method, Method("parameter"));
        Assert.Same(property, AsyncCancellationProtocol.FindIsCancelled(owner));
        Assert.Same(method, AsyncCancellationProtocol.FindSetCancelled(owner));
    }

    private static NamedTypeSymbol Owner(params Symbol[] members)
    {
        var owner = MetadataSymbolFixture.Named("Owner", "Example.Protocol");
        MetadataSymbolFixture.Set(owner, "GetMembers", new Func<object?[]?, object?>(args =>
            members.Where(m => m.Name == (string)args![0]!).ToImmutableArray()));
        return owner;
    }

    private static TypeSymbol Type(SpecialType special)
    {
        var type = MetadataSymbolFixture.Named("Core", "Example.Type");
        MetadataSymbolFixture.Set(type, "get_SpecialType", special);
        return type;
    }

    private static PropertySymbol Property(string shape)
    {
        var property = MetadataSymbolFixture.Make<PropertySymbol>(SymbolKind.Property, shape == "wrongName" ? "IsCanceled" : "IsCancelled");
        MetadataSymbolFixture.Set(property, "get_IsStatic", shape == "static");
        MetadataSymbolFixture.Set(property, "get_Parameters", Parameters(shape == "indexer"));
        MetadataSymbolFixture.Set(property, "get_Type", Type(shape == "nonBoolean" ? SpecialType.System_Int32 : SpecialType.System_Boolean));
        var getter = Method(shape == "privateGetter" ? "private" : shape == "staticGetter" ? "static" : "valid");
        MetadataSymbolFixture.Set(property, "get_GetMethod", shape == "noGetter" ? null : getter);
        return property;
    }

    private static MethodSymbol Method(string shape)
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, shape == "wrongName" ? "SetCanceled" : "SetCancelled");
        MetadataSymbolFixture.Set(method, "get_IsStatic", shape == "static");
        MetadataSymbolFixture.Set(method, "get_IsGenericMethod", shape == "generic");
        MetadataSymbolFixture.Set(method, "get_Parameters", Parameters(shape == "parameter"));
        MetadataSymbolFixture.Set(method, "get_ReturnType", Type(shape == "unit" ? SpecialType.System_Unit : shape == "valueReturn" ? SpecialType.System_Int32 : SpecialType.System_Void));
        MetadataSymbolFixture.Set(method, "get_DeclaredAccessibility", shape == "private" ? Accessibility.Private : Accessibility.Public);
        return method;
    }

    private static ImmutableArray<ParameterSymbol> Parameters(bool present) => present
        ? [MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value")]
        : [];
}
