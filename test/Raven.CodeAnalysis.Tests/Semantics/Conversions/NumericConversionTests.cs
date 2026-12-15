namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class NumericConversionTests
{
    [Fact]
    public void FixedWidthNumericConversionsMatchTheLanguageTable() =>
        AssertFixedWidth(NumericConversion.Classify, includeIdentity: false);

    internal static void AssertFixedWidth(Func<SpecialType, SpecialType, Conversion> classify, bool includeIdentity = true)
    {
        (SpecialType Type, int Bits, bool Signed)[] integers =
        [
            (SpecialType.System_SByte, 8, true), (SpecialType.System_Byte, 8, false),
            (SpecialType.System_Int16, 16, true), (SpecialType.System_UInt16, 16, false),
            (SpecialType.System_Int32, 32, true), (SpecialType.System_UInt32, 32, false),
            (SpecialType.System_Int64, 64, true), (SpecialType.System_UInt64, 64, false),
            (SpecialType.System_Char, 16, false)
        ];
        SpecialType[] realTypes = [SpecialType.System_Single, SpecialType.System_Double, SpecialType.System_Decimal];
        var all = integers.Select(x => x.Type).Concat(realTypes).ToArray();
        foreach (var from in all)
            foreach (var to in all)
            {
                var expected = from == to;
                var sourceInteger = integers.SingleOrDefault(x => x.Type == from);
                var targetInteger = integers.SingleOrDefault(x => x.Type == to);
                if (sourceInteger.Bits != 0)
                {
                    expected |= realTypes.Contains(to);
                    if (targetInteger.Bits != 0 && to != SpecialType.System_Char)
                        expected |= sourceInteger.Signed == targetInteger.Signed
                            ? sourceInteger.Bits <= targetInteger.Bits
                            : !sourceInteger.Signed && targetInteger.Signed && sourceInteger.Bits < targetInteger.Bits;
                }
                expected |= from == SpecialType.System_Single && to == SpecialType.System_Double;
                if (from == to && !includeIdentity)
                    continue;

                var conversion = classify(from, to);
                Assert.True(conversion.Exists, $"{from} -> {to}");
                Assert.Equal(from == to, conversion.IsIdentity);
                Assert.Equal(from != to, conversion.IsNumeric);
                Assert.True(conversion.IsImplicit == expected, $"{from} -> {to}");
            }
    }

    [Theory]
    [InlineData(SpecialType.System_SByte, -128, 127)]
    [InlineData(SpecialType.System_Byte, 0, 255)]
    [InlineData(SpecialType.System_Int16, -32768, 32767)]
    [InlineData(SpecialType.System_UInt16, 0, 65535)]
    [InlineData(SpecialType.System_Char, 0, 65535)]
    [InlineData(SpecialType.System_UInt32, 0, int.MaxValue)]
    [InlineData(SpecialType.System_UInt64, 0, int.MaxValue)]
    [InlineData(SpecialType.System_UIntPtr, 0, int.MaxValue)]
    public void ConstantConversionRequiresRepresentableValue(SpecialType target, int min, int max)
    {
        Assert.True(NumericConversion.FitsInt32Constant(min, target));
        Assert.True(NumericConversion.FitsInt32Constant(max, target));
        Assert.False(NumericConversion.FitsInt32Constant(min - 1, target));
        if (max < int.MaxValue)
            Assert.False(NumericConversion.FitsInt32Constant(max + 1, target));
    }

    [Fact]
    public void ConstantRepresentationsPreserveTheInt32LiteralContract()
    {
        object[] allowed = [(byte)1, (sbyte)1, (short)1, (ushort)1, (char)1, 1];
        foreach (var value in allowed)
            Assert.True(NumericConversion.FitsInt32Constant(value, SpecialType.System_Byte));
        object?[] rejected = [1L, 1u, 1.0, "1", false, null];
        foreach (var value in rejected)
            Assert.False(NumericConversion.FitsInt32Constant(value, SpecialType.System_Byte));
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, SpecialType.System_IntPtr, true)]
    [InlineData(SpecialType.System_UInt32, SpecialType.System_UIntPtr, true)]
    [InlineData(SpecialType.System_IntPtr, SpecialType.System_Int64, true)]
    [InlineData(SpecialType.System_UIntPtr, SpecialType.System_UInt64, true)]
    [InlineData(SpecialType.System_Int64, SpecialType.System_IntPtr, false)]
    [InlineData(SpecialType.System_UIntPtr, SpecialType.System_Int64, false)]
    [InlineData(SpecialType.System_IntPtr, SpecialType.System_UIntPtr, false)]
    public void NativeConversionsRespectPortableRanges(SpecialType source, SpecialType destination, bool implicitConversion)
    {
        var conversion = NumericConversion.Classify(source, destination);
        Assert.True(conversion.IsNumeric);
        Assert.Equal(implicitConversion, conversion.IsImplicit);
    }

    [Fact]
    public void OrdinaryNumericClassificationExcludesIdentityAndUnrelatedTypes()
    {
        Assert.False(NumericConversion.Classify(SpecialType.System_Int32, SpecialType.System_Int32).Exists);
        Assert.False(NumericConversion.Classify(SpecialType.System_String, SpecialType.System_Int32).Exists);
        Assert.False(NumericConversion.Classify(SpecialType.System_Char, SpecialType.System_Boolean).Exists);
    }
}
