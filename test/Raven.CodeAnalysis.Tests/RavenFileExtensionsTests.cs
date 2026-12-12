namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class RavenFileExtensionsTests
{
    [Theory]
    [InlineData("src/App.rvn", true)]
    [InlineData("src/App.RVN", true)]
    [InlineData("App.RaV", true)]
    [InlineData("App.rvnproj", false)]
    [InlineData("App.rvn.bak", false)]
    [InlineData("dir.rvn/Input", false)]
    [InlineData("", false)]
    public void RecognizesOnlyCurrentAndLegacySourceExtensions(string path, bool expected)
    {
        Assert.Equal(expected, RavenFileExtensions.HasRavenExtension(path));
    }

    [Fact]
    public void PublishedExtensionsPreserveOrderAndExcludeProjects()
    {
        const string current = RavenFileExtensions.Raven;
        const string legacy = RavenFileExtensions.LegacyRaven;
        const string project = RavenFileExtensions.Project;
        Assert.Equal((".rvn", ".rav", ".rvnproj"), (current, legacy, project));
        Assert.Equal(new[] { current, legacy }, RavenFileExtensions.All);
    }

    [Fact]
    public void NullPathsIdentifyTheOffendingArgument()
    {
        Assert.Throws<ArgumentNullException>("path", () => RavenFileExtensions.HasRavenExtension(null!));
        Assert.Throws<ArgumentNullException>("path", () => RavenFileExtensions.HasProjectExtension(null!));
    }

    [Theory]
    [InlineData("App.rvnproj")]
    [InlineData("App.RVNPROJ")]
    public void HasProjectExtension_AcceptsRavenMsBuildProjects(string path)
    {
        RavenFileExtensions.HasProjectExtension(path).ShouldBeTrue();
    }

    [Theory]
    [InlineData("App.ravenproj")]
    [InlineData("App.csproj")]
    [InlineData("App.rvn")]
    public void HasProjectExtension_RejectsOtherExtensions(string path)
    {
        RavenFileExtensions.HasProjectExtension(path).ShouldBeFalse();
    }
}
