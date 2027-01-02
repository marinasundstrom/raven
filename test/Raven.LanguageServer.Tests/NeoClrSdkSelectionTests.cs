using Shouldly;

using Xunit;

namespace Raven.LanguageServer.Tests;

[Trait("Target", "NeoCLR")]
public sealed class NeoClrSdkSelectionTests : IDisposable
{
    private readonly DirectoryInfo _home = Directory.CreateTempSubdirectory();
    private readonly Dictionary<string, string> _environment = new();

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReadsSelectedBundleForMsBuildAndToml(bool customHome)
    {
        var cliHome = _home.CreateSubdirectory(customHome ? "alternate" : ".neo");
        _environment[OperatingSystem.IsWindows() ? "USERPROFILE" : "HOME"] = _home.FullName;
        if (customHome)
            _environment["NEO_CLI_HOME"] = cliHome.FullName;
        var bundle = _home.CreateSubdirectory("preview bundle");
        var bin = bundle.CreateSubdirectory("bin");
        File.WriteAllText(Path.Combine(bin.FullName, OperatingSystem.IsWindows() ? "neoclr.exe" : "neoclr"), "");
        var manifest = Path.Combine(bundle.FullName, "manifest.json");
        File.WriteAllText(manifest, "{}");
        File.WriteAllText(Path.Combine(cliHome.FullName, "sdk-root"), bundle.FullName);

        Configure();

        _environment["NeoClrBundleRoot"].ShouldBe(bundle.FullName);
        _environment["NeoClrReleaseManifest"].ShouldBe(manifest);
    }

    [Fact]
    public void PreservesExplicitSettings()
    {
        _environment["NeoClrBundleRoot"] = _home.FullName;
        _environment["NeoClrReleaseManifest"] = "custom.json";
        File.WriteAllText(Path.Combine(_home.FullName, "manifest.json"), "{}");

        Configure();

        _environment["NeoClrBundleRoot"].ShouldBe(_home.FullName);
        _environment["NeoClrReleaseManifest"].ShouldBe("custom.json");
    }

    [Fact]
    public void MissingOrStaleSelectionLeavesEnvironmentAlone()
    {
        _environment["NEO_CLI_HOME"] = _home.FullName;
        Configure();
        File.WriteAllText(Path.Combine(_home.FullName, "sdk-root"), Path.Combine(_home.FullName, "removed"));
        Configure();
        _environment.Count.ShouldBe(1);
    }

    private void Configure() =>
        NeoClrSdkSelection.Configure(key => _environment.GetValueOrDefault(key), (key, value) => _environment[key] = value);

    public void Dispose() => _home.Delete(true);
}
