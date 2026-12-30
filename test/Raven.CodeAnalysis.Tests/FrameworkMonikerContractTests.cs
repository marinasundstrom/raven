using MonikerContract = Raven.CodeAnalysis.TargetFrameworkMoniker;
using VersionContract = Raven.CodeAnalysis.TargetFrameworkVersion;
using FrameworkIdentity = Raven.CodeAnalysis.FrameworkId;
namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class FrameworkMonikerContractTests
{
    [Fact]
    public void DocumentedFrameworkMonikersRoundTrip()
    {
        foreach (var text in new[] { "net11.0", "netstandard2.1", "netcoreapp3.1", "netnano1.0", "net48", "net481", "net403" })
        {
            Assert.True(MonikerContract.TryParse(text, out var value), text);
            Assert.Equal(text, value!.ToTfm());
            Assert.Equal(text, MonikerContract.Parse(value.ToFrameworkString()).ToTfm());
            Assert.Equal(text, value.Raw);
        }
    }

    [Fact]
    public void InvalidInputCannotMatchOnlyASubstring()
    {
        foreach (var text in new string?[] { null, "", "  ", "xnetcoreapp3.1", "netstandard2.1junk", "netnano1.0garbage", "net11.0junk", "net11.0-windows!", "net8", "netstandard", "net11.0\nextra" })
        {
            Assert.False(MonikerContract.TryParse(text, out var value), text);
            Assert.Null(value);
        }
        Assert.Throws<FormatException>(() => MonikerContract.Parse("broken"));
    }

    [Fact]
    public void PlatformNamesAndVersionsArePreserved()
    {
        var unversioned = MonikerContract.Parse("net11.0-windows");
        Assert.Equal("windows", unversioned.TargetPlatform);
        Assert.Null(unversioned.TargetPlatformVersion);
        Assert.Equal("net11.0-windows", unversioned.ToTfm());
        var android = MonikerContract.Parse("net11.0-Android34");
        Assert.Equal("android", android.TargetPlatform);
        Assert.Equal(new Version(34, 0), android.TargetPlatformVersion);
        var windows = MonikerContract.Parse("net11.0-windows10.0.19041.7");
        Assert.Equal(new Version(10, 0, 19041, 7), windows.TargetPlatformVersion);
        Assert.Equal("net11.0-windows10.0.19041.7", windows.ToTfm());
    }

    [Fact]
    public void FullNamesAndWhitespaceKeepFrameworkIdentity()
    {
        foreach (var pair in new[] {
            (".NETCoreApp,Version=v11.0", FrameworkIdentity.NetCoreApp),
            (".NETStandard,Version=v2.1", FrameworkIdentity.NetStandard),
            (".NETFramework,Version=v4.8.1", FrameworkIdentity.NetFramework),
            (".NETnanoFramework,Version=v1.0", FrameworkIdentity.NetNanoFramework) })
        {
            var value = MonikerContract.Parse("  " + pair.Item1 + "  ");
            Assert.Equal(pair.Item2, value.Framework);
            Assert.Equal(pair.Item1, value.Raw);
            Assert.Equal(pair.Item1, value.ToFrameworkString());
        }
    }

    [Fact]
    public void PublicApiShapeIsPreserved()
    {
        Assert.True(typeof(FrameworkIdentity).IsPublic);
        Assert.True(typeof(MonikerContract).IsPublic);
        Assert.True(typeof(MonikerContract).IsSealed);
        Assert.True(typeof(VersionContract).IsPublic);
        Assert.True(typeof(VersionContract).IsSealed);
    }

    [Fact]
    public void RecordsPreserveValuesAndWrapperFormatting()
    {
        var first = MonikerContract.Parse("net11.0");
        var second = MonikerContract.Parse("net11.0");
        Assert.Equal(first, second);
        Assert.True(first == second);
        Assert.Equal(first.GetHashCode(), second.GetHashCode());
        Assert.NotEqual(first, first with { Raw = "different" });
        var wrapper = new VersionContract(first);
        Assert.Equal(first.ToTfm(), wrapper.ToTfm());
        Assert.Equal(first.ToFrameworkString(), wrapper.ToFrameworkString());
        Assert.Equal(first.GetDisplayName(), wrapper.GetDisplayName());
        Assert.Equal(wrapper, new VersionContract(second));
        Assert.Equal(".NET 11.0 (Windows 10.0)", new MonikerContract(FrameworkIdentity.NetCoreApp, new Version(11, 0), "windows", new Version(10, 0)).GetDisplayName());
    }

    [Fact]
    public void FrameworkDisplayNamePreservesBuildVersion()
    {
        Assert.Equal(".NET Framework 4.8.1", new MonikerContract(FrameworkIdentity.NetFramework, new Version(4, 8, 1)).GetDisplayName());
    }

    [Fact]
    public void UnknownFrameworkUsesRawNameWithoutRecursion()
    {
        var value = new MonikerContract((FrameworkIdentity)999, new Version(1, 2), Raw: "custom");
        Assert.Equal("custom", value.ToTfm());
        Assert.Equal("custom", value.ToFrameworkString());
        Assert.Equal("custom", value.GetDisplayName());
        Assert.Equal("custom", value.ToString());
    }

    [Fact]
    public void UnknownFrameworkWithoutRawHasDeterministicFallback()
    {
        var value = new MonikerContract((FrameworkIdentity)999, new Version(1, 2));
        Assert.Equal("999,Version=v1.2", value.ToTfm());
        Assert.Equal("999,Version=v1.2", value.ToFrameworkString());
        Assert.Equal("999,Version=v1.2", value.GetDisplayName());
        Assert.Equal("999,Version=v1.2", value.ToString());
    }

}
