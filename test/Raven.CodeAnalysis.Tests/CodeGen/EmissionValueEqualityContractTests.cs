using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class EmissionValueEqualityContractTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void InfoEqualityAgreesAcrossTypedBoxedAndCollectionUse(bool captured, bool spilled)
    {
        var symbol = MetadataSymbolFixture.Named("Owner", "Example.Value");
        var info = EmitInfo.ForAddress(symbol, wasCaptured: captured, wasSpilledToLocal: spilled);
        var equal = EmitInfo.ForAddress(symbol, wasCaptured: captured, wasSpilledToLocal: spilled);
        IEquatable<EmitInfo> typed = info;
        Assert.True(typed.Equals(equal));
        Assert.True(info.Equals((object)equal));
        Assert.True(info == equal);
        Assert.False(info != equal);
        Assert.Equal(info.GetHashCode(), equal.GetHashCode());
        Assert.Contains(equal, new HashSet<EmitInfo> { info });
        Assert.False(info.Equals((object?)null));
        Assert.False(info.Equals((object)EmitContext.Address));
        foreach (var different in new[]
        {
            EmitInfo.ForAddress(symbol, wasCaptured: !captured, wasSpilledToLocal: spilled),
            EmitInfo.ForAddress(symbol, wasCaptured: captured, wasSpilledToLocal: !spilled),
            EmitInfo.ForValue(symbol, wasCaptured: captured),
            EmitInfo.None
        })
        {
            Assert.False(typed.Equals(different));
            Assert.False(info.Equals((object)different));
            Assert.False(info == different);
            Assert.True(info != different);
            Assert.DoesNotContain(different, new HashSet<EmitInfo> { info });
        }
    }
}
