using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

public sealed class BoxingConversionTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData(TypeKind.Struct, SpecialType.System_Object, true)]
    [InlineData(TypeKind.Struct, SpecialType.System_ValueType, true)]
    [InlineData(TypeKind.Struct, SpecialType.System_Enum, false)]
    [InlineData(TypeKind.Enum, SpecialType.System_Enum, true)]
    [InlineData(TypeKind.Enum, SpecialType.System_ValueType, true)]
    [InlineData(TypeKind.Class, SpecialType.System_Object, false)]
    public void ValueAndCarrierMustMatchInBothDirections(TypeKind kind, SpecialType special, bool expected) =>
        AssertPair(Type("Item", kind), Carrier(special), expected);

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void InterfaceMustBeImplemented(bool implements)
    {
        var value = Type("Item", TypeKind.Struct);
        var face = Type("Face", TypeKind.Interface);
        if (implements)
            value.SetInterfaces([face]);
        AssertPair(value, face, implements);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void OpenResultRequiresProjectionSupport(bool enabled)
    {
        var projection = new FunctionReturnTypeSymbolImplementation(Parameter("T", 0), Type("Unit", TypeKind.Struct));
        AssertPair(projection, Carrier(SpecialType.System_Object), enabled, enabled);
        AssertPair(projection, Carrier(SpecialType.System_ValueType), false, enabled);
    }

    private static void AssertPair(TypeSymbol value, TypeSymbol carrier, bool expected, bool supportsProjection = false)
    {
        var box = BoxingConversion.Classify(value, carrier, supportsProjection);
        var unbox = BoxingConversion.Classify(carrier, value, supportsProjection);
        Assert.Equal(expected, box.Exists);
        Assert.Equal(expected, unbox.Exists);
        if (expected)
        {
            Assert.True(box.IsBoxing && box.IsImplicit);
            Assert.True(unbox.IsUnboxing && unbox.IsExplicit);
            Assert.False(box.IsReference || unbox.IsReference);
        }
    }

    private static NamedTypeSymbol Carrier(SpecialType special)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString(), TypeKind.Class);
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsNullable", false);
        return type;
    }

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
}
