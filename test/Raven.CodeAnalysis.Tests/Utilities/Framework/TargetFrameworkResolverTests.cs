using Raven.CodeAnalysis;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class TargetFrameworkResolverTests
{
    [Fact]
    public void ResolveLatestInstalledVersion_returns_installed_framework()
    {
        var version = TargetFrameworkResolver.ResolveLatestInstalledVersion();
        Assert.Contains(version, TargetFrameworkResolver.GetInstalledVersions());
        Assert.Equal(version, TargetFrameworkResolver.ResolveVersion(" "));
        Assert.Equal(version.ToFrameworkString(), TargetFrameworkUtil.GetLatestFramework());
    }

    [Fact]
    public void ExplicitInvalidAndUninstalledFrameworksAreRejected()
    {
        Assert.Throws<FormatException>(() => TargetFrameworkResolver.ResolveVersion("invalid"));
        var error = Assert.Throws<InvalidOperationException>(() => TargetFrameworkResolver.ResolveVersion("net9999.0"));
        Assert.Contains("net9999.0", error.Message);
    }
}
