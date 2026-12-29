using System;
using System.IO;
using System.Text.Json;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "DotNet")]
public sealed class NuGetFrameworkPackResolverTests : IDisposable
{
    private readonly string _root = Directory.CreateTempSubdirectory().FullName;

    [Theory]
    [InlineData("[10.0.1, 10.0.1]", "10.0.1")]
    [InlineData("10.0.0", "10.0.3-preview.2")]
    [InlineData("9.0.0", "11.0.0")]
    public void DownloadsPreferExactThenCompatibleThenLatest(string version, string expected)
    {
        foreach (var installed in new[] { "10.0.1", "10.0.3-preview.2", "11.0.0", "---" })
            WriteAssembly("shared", "Example", installed);

        using var assets = JsonDocument.Parse($$$$$"""
            {"project":{"frameworks":{"net10.0/linux-x64":{
              "downloadDependencies":[{"name":"Example.Ref","version":"{{{{{version}}}}}"}],
              "frameworkReferences":{"Example":{}}
            }}}}
            """);
        var paths = NuGetFrameworkPackResolver.Resolve(assets.RootElement, "net10.0", [_root]);
        Assert.Equal(Path.Combine(_root, "shared", "Example", expected, "Example.dll"), Assert.Single(paths));
    }

    [Theory]
    [InlineData("net10.0", "10.0.2")]
    [InlineData("custom", "11.0.0")]
    public void FrameworkReferencesFallBackToInstalledPacks(string tfm, string expected)
    {
        foreach (var version in new[] { "10.0.2", "11.0.0" })
        {
            WriteAssembly("packs", "Example.Ref", version, "ref", tfm.ToUpperInvariant());
            WriteAssembly("packs", "Microsoft.NETCore.App.Ref", version, "ref", tfm);
        }

        using var assets = JsonDocument.Parse($$$$$"""
            {"project":{"frameworks":{"{{{{{tfm}}}}}":{
              "frameworkReferences":{"Microsoft.NETCore.App":{},"Example":{}}
            }}}}
            """);
        var paths = NuGetFrameworkPackResolver.Resolve(assets.RootElement, tfm, [_root]);
        Assert.Equal(Path.Combine(_root, "packs", "Example.Ref", expected, "ref", tfm, "Example.dll"),
            Assert.Single(paths), ignoreCase: true);
    }

    [Fact]
    public void FirstRootWithRuntimeWinsOverReferencePack()
    {
        WriteAssembly("shared", "Example", "11.0.0");
        WriteAssembly("packs", "Example.Ref", "11.0.0", "ref", "net11.0");
        using var assets = JsonDocument.Parse("""
            {"project":{"frameworks":{"net11.0":{"frameworkReferences":{"Example":{}}}}}}
            """);
        var paths = NuGetFrameworkPackResolver.Resolve(assets.RootElement, "net11.0", [Path.Combine(_root, "absent"), _root]);
        Assert.Equal(Path.Combine(_root, "shared", "Example", "11.0.0", "Example.dll"), Assert.Single(paths));
    }

    private void WriteAssembly(params string[] parts)
    {
        var dir = Path.Combine(_root, Path.Combine(parts));
        Directory.CreateDirectory(dir);
        File.WriteAllBytes(Path.Combine(dir, "Example.dll"), []);
    }

    public void Dispose() => Directory.Delete(_root, recursive: true);
}
