using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class PointerConversionTests
{
    [Theory]
    [InlineData(SpecialType.System_Int32, true)]
    [InlineData(SpecialType.System_UInt64, true)]
    [InlineData(SpecialType.System_IntPtr, true)]
    [InlineData(SpecialType.System_UIntPtr, true)]
    [InlineData(SpecialType.System_Char, false)]
    [InlineData(SpecialType.System_Single, false)]
    [InlineData(SpecialType.System_Boolean, false)]
    public void IntegerConversionsAreExplicitInBothDirections(SpecialType kind, bool supported)
    {
        var number = Named("Lib", "Example.Number");
        Set(number, "get_SpecialType", kind);
        var pointer = Pointer(number);
        foreach (var conversion in new[] { PointerConversion.Classify(pointer, number), PointerConversion.Classify(number, pointer) })
        {
            Assert.Equal(supported, conversion.Exists);
            Assert.Equal(supported, conversion.IsPointer);
            Assert.False(conversion.IsImplicit);
        }
    }

    [Fact]
    public void ErasingThePointeeIsImplicitAndRestoringItIsExplicit()
    {
        var element = Named("Lib", "Example.Void");
        Set(element, "get_SpecialType", SpecialType.System_Void);
        var erased = Pointer(element);
        var typed = Pointer(Named("Lib", "Example.Item"));
        Assert.True(PointerConversion.Classify(typed, erased) is { IsPointer: true, IsImplicit: true });
        Assert.True(PointerConversion.Classify(erased, typed) is { IsPointer: true, IsExplicit: true });
    }

    [Fact]
    public void ManagedLocationsRequireMatchingStorageAndPreserveAliases()
    {
        var element = Named("Lib", "Example.Item");
        var alias = Named("Lib", "Example.Alias");
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", element);
        var address = Make<AddressTypeSymbol>(SymbolKind.Type, "location");
        Set(address, "get_ReferencedType", alias);
        var reference = new RefTypeSymbol(element);
        var other = Pointer(Named("Lib", "Example.Other"));

        Assert.True(PointerConversion.Classify(address, reference) is { IsImplicit: true, IsPointer: false, IsAlias: true });
        Assert.True(PointerConversion.Classify(address, Pointer(element)) is { IsImplicit: true, IsPointer: true, IsAlias: true });
        Assert.True(PointerConversion.Classify(reference, Pointer(alias)) is { IsImplicit: true, IsPointer: true, IsAlias: true });
        Assert.False(PointerConversion.Classify(address, other).Exists);
        Assert.False(PointerConversion.Classify(reference, other).Exists);
    }

    private static PointerTypeSymbol Pointer(TypeSymbol element)
    {
        var pointer = Make<PointerTypeSymbol>(SymbolKind.Type, "pointer", TypeKind.Pointer);
        Set(pointer, "get_PointedAtType", element);
        return pointer;
    }
}
