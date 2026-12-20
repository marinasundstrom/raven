using Raven.CodeAnalysis.CodeGen.Portable;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearRangeArrayTests
{
    [Theory]
    [InlineData(int.MaxValue, int.MinValue, false, 0)]
    [InlineData(int.MinValue, int.MinValue, true, 0)]
    [InlineData(int.MaxValue, int.MaxValue, false, 1)]
    [InlineData(-2, 2, true, 4)]
    [InlineData(-2, 2, false, 5)]
    [InlineData(int.MinValue, -1, true, int.MaxValue)]
    [InlineData(1, int.MaxValue, false, int.MaxValue)]
    public void LengthUsesWideArithmeticBeforeNarrowing(int first, int last, bool upperExclusive, int expected)
    {
        Assert.True(LinearRangeArray.TryLength(first, last, upperExclusive, out var length));
        Assert.Equal(expected, length);
    }

    [Theory]
    [InlineData(0, int.MaxValue, false)]
    [InlineData(int.MinValue, 0, true)]
    [InlineData(int.MinValue, int.MaxValue, false)]
    public void ExcessLengthIsRejectedBeforeAllocation(int first, int last, bool upperExclusive)
    {
        Assert.False(LinearRangeArray.TryLength(first, last, upperExclusive, out _));
    }
}
