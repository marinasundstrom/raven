using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEParameterConversionContractTests
{
    [Theory]
    [InlineData("System.Int32", "System.Int32", 1)]
    [InlineData("System.String[]", "System.String[]", 1)]
    [InlineData("System.String[][]", "System.String[][]", 1)]
    [InlineData("System.Byte", "System.UInt16", 2)]
    [InlineData("System.SByte", "System.Int16", 2)]
    [InlineData("System.Int16", "System.Int32", 2)]
    [InlineData("System.UInt16", "System.UInt32", 2)]
    [InlineData("System.Int32", "System.Int64", 2)]
    [InlineData("System.UInt32", "System.UInt64", 2)]
    [InlineData("System.Int64", "System.Decimal", 2)]
    [InlineData("System.UInt64", "System.Single", 2)]
    [InlineData("System.Single", "System.Double", 2)]
    [InlineData("System.Int32", "System.Object", 3)]
    [InlineData("System.String", "System.Object", 3)]
    [InlineData("System.String[]", "System.Object", 3)]
    public void KnownConversionsRetainTheirRanking(string source, string target, int expected)
    {
        Assert.True(PEParameterConversions.TryClassify(source, target, out var conversion));
        Assert.Equal((ParameterConversionKind)expected, conversion);
    }

    [Theory]
    [InlineData("System.Boolean", "System.Int64")]
    [InlineData("System.Int64", "System.Int32")]
    [InlineData("System.Char", "System.Int32")]
    [InlineData("System.String[]", "System.Object[]")]
    [InlineData("System.String", "System.IComparable")]
    [InlineData("System.Int32", "System.Nullable`1[System.Int32]")]
    [InlineData("System.Int32", null)]
    [InlineData("System.Int32", "")]
    [InlineData("System.Int32", " ")]
    public void UnprovenConversionsRemainAvailableToFullAnalysis(string source, string? target)
    {
        Assert.False(PEParameterConversions.TryClassify(source, target, out var conversion));
        Assert.Equal(ParameterConversionKind.None, conversion);
    }

    [Theory]
    [InlineData(SpecialType.System_Boolean, "System.Boolean")]
    [InlineData(SpecialType.System_Byte, "System.Byte")]
    [InlineData(SpecialType.System_Char, "System.Char")]
    [InlineData(SpecialType.System_Decimal, "System.Decimal")]
    [InlineData(SpecialType.System_Double, "System.Double")]
    [InlineData(SpecialType.System_Int16, "System.Int16")]
    [InlineData(SpecialType.System_Int32, "System.Int32")]
    [InlineData(SpecialType.System_Int64, "System.Int64")]
    [InlineData(SpecialType.System_Object, "System.Object")]
    [InlineData(SpecialType.System_SByte, "System.SByte")]
    [InlineData(SpecialType.System_Single, "System.Single")]
    [InlineData(SpecialType.System_String, "System.String")]
    [InlineData(SpecialType.System_UInt16, "System.UInt16")]
    [InlineData(SpecialType.System_UInt32, "System.UInt32")]
    [InlineData(SpecialType.System_UInt64, "System.UInt64")]
    public void MapsSupportedPrimitiveNames(SpecialType specialType, string expected)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "primitive");
        Set(type, "get_SpecialType", specialType);
        Assert.True(PEParameterConversions.TryGetSpecialTypeMetadataName(type, out var name));
        Assert.Equal(expected, name);
    }

    [Theory]
    [InlineData(1, true)]
    [InlineData(2, false)]
    public void MapsOnlySupportedArrayRanks(int rank, bool expected)
    {
        var element = Make<TypeSymbol>(SymbolKind.Type, "string", TypeKind.Class);
        Set(element, "get_SpecialType", SpecialType.System_String);
        Set(element, "get_IsNullable", false);
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "array", TypeKind.Array);
        Set(array, "get_Rank", rank);
        Set(array, "get_ElementType", element);
        Assert.Equal(expected, PEParameterConversions.TryGetSpecialTypeMetadataName(array, out var name));
        Assert.Equal(expected ? "System.String[]" : string.Empty, name);
    }

    [Fact]
    public void UnknownTypesDoNotAcquireMetadataIdentity()
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "custom", TypeKind.Class);
        Assert.False(PEParameterConversions.TryGetSpecialTypeMetadataName(type, out var name));
        Assert.Equal(string.Empty, name);
    }
}
