using System.Text;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ResourceDescriptionContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DescriptionRetainsNameVisibilityAndLazyFactory(bool isPublic)
    {
        var calls = 0;
        var resource = new ResourceDescription("exact.resource", () => { calls++; return new MemoryStream(Encoding.UTF8.GetBytes("data")); }, isPublic);
        Assert.Equal("exact.resource", resource.ResourceName);
        Assert.Equal(isPublic, resource.IsPublic);
        Assert.Equal(0, calls);
        using var first = resource.OpenStream();
        using var second = resource.OpenStream();
        Assert.NotSame(first, second);
        Assert.Equal(2, calls);
        Assert.Equal('d', first.ReadByte());
        Assert.Equal('d', second.ReadByte());
    }

    [Fact]
    public void InvalidDescriptionArgumentsAreRejectedBeforeProviderInvocation()
    {
        Assert.Throws<ArgumentNullException>(() => new ResourceDescription(null!, () => throw new Exception(), true));
        Assert.Throws<ArgumentException>(() => new ResourceDescription("", () => throw new Exception(), true));
        Assert.Throws<ArgumentNullException>(() => new ResourceDescription("name", null!, true));
    }
}
