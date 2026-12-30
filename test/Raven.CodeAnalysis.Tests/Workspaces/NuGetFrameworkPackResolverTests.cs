using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Xml.Linq;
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

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RestoreProjectPreservesEvaluatedWindowsTargetingAndImportedPackages(bool enabled)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var project = Path.Combine(_root, "App.rvnproj");
        File.WriteAllText(project, """
            <Project>
              <PropertyGroup><TargetFramework>net10.0-windows</TargetFramework></PropertyGroup>
              <Import Project="Dependencies.props" />
            </Project>
            """);
        File.WriteAllText(Path.Combine(_root, "Dependencies.props"), $$"""
            <Project>
              <PropertyGroup><EnableWindowsTargeting>{{enabled}}</EnableWindowsTargeting></PropertyGroup>
              <ItemGroup>
                <PackageReference Include="Example.Forms" Version="1.0.0" />
                <FrameworkReference Include="Microsoft.WindowsDesktop.App.WindowsForms" />
              </ItemGroup>
            </Project>
            """);
        var evaluation = MsBuildProjectEvaluator.Evaluate(project, RavenProjectConventions.Default);
        var restore = Path.Combine(_root, "Restore.csproj");
        NuGetPackageResolver.WriteTemporaryRestoreProject(restore, evaluation.TargetFramework!,
            evaluation.PackageReferences, evaluation.FrameworkReferences, evaluation.EnableWindowsTargeting);
        var xml = XDocument.Load(restore);
        Assert.Equal(enabled, (bool?)xml.Descendants("EnableWindowsTargeting").SingleOrDefault() ?? false);
        Assert.Equal("Example.Forms", (string?)xml.Descendants("PackageReference").Single().Attribute("Include"));
        Assert.Equal("Microsoft.WindowsDesktop.App.WindowsForms",
            (string?)xml.Descendants("FrameworkReference").Single().Attribute("Include"));
    }

    [Fact]
    public void WindowsDesktopProjectOpensFromCurrentAssetsWithoutPlatformNamedHostPack()
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var project = Path.Combine(_root, "App.rvnproj");
        File.WriteAllText(project, """
            <Project>
              <PropertyGroup><TargetFramework>net10.0-windows</TargetFramework></PropertyGroup>
              <ItemGroup>
                <FrameworkReference Include="Microsoft.WindowsDesktop.App.WindowsForms" />
                <PackageReference Include="Example.Forms" Version="1.0.0" />
              </ItemGroup>
            </Project>
            """);
        var obj = Directory.CreateDirectory(Path.Combine(_root, "obj"));
        var assembly = typeof(NuGetFrameworkPackResolverTests).Assembly.Location;
        File.WriteAllText(Path.Combine(obj.FullName, "project.assets.json"), JsonSerializer.Serialize(new
        {
            targets = new Dictionary<string, object>
            {
                ["net10.0-windows"] = new Dictionary<string, object>
                {
                    ["Example.Forms/1.0.0"] = new { compile = new Dictionary<string, object> { [Path.GetFileName(assembly)] = new { } } }
                }
            },
            libraries = new Dictionary<string, object> { ["Example.Forms/1.0.0"] = new { path = Path.GetDirectoryName(assembly) } }
        }));

        var workspace = RavenWorkspace.Create(targetFramework: "net11.0", projectSystemService: new MsBuildProjectSystemService());
        var id = workspace.OpenProject(project);
        Assert.Contains(workspace.CurrentSolution.GetProject(id)!.MetadataReferences.OfType<PortableExecutableReference>(),
            reference => reference.FilePath == assembly);
    }

    [Theory]
    [InlineData("WindowsForms", "Forms.dll", true)]
    [InlineData("WPF", "Presentation.dll", false)]
    public void WindowsDesktopProjectUsesBaseFrameworkAndOnlyRequestedProfile(string profile, string expected, bool downloaded)
    {
        const string version = "10.0.15";
        foreach (var pack in new[] { "Microsoft.NETCore.App.Ref", "Microsoft.WindowsDesktop.App.Ref" })
        {
            var directory = downloaded
                ? Path.Combine(_root, pack.ToLowerInvariant(), version)
                : Path.Combine(_root, "packs", pack, version);
            var data = Directory.CreateDirectory(Path.Combine(directory, "data"));
            var refs = Directory.CreateDirectory(Path.Combine(directory, "ref", "net10.0"));
            var manifest = pack == "Microsoft.NETCore.App.Ref"
                ? """<FileList><File Type="Managed" Path="ref/net10.0/System.Runtime.dll" /></FileList>"""
                : """
                <FileList>
                  <File Type="Managed" Path="ref/net10.0/Forms.dll" Profile="WindowsForms" />
                  <File Type="Managed" Path="ref/net10.0/Presentation.dll" Profile="WPF" />
                  <File Type="Managed" Path="ref/net10.0/Shared.dll" Profile="WindowsForms;WPF" />
                  <File Type="Analyzer" Path="Analyzer.dll" />
                </FileList>
                """;
            File.WriteAllText(Path.Combine(data.FullName, "FrameworkList.xml"), manifest);
            foreach (var file in XDocument.Parse(manifest).Descendants("File"))
                File.WriteAllBytes(Path.Combine(refs.FullName, Path.GetFileName(file.Attribute("Path")!.Value)), []);
        }

        var downloads = downloaded ? """
            [{"name":"Microsoft.NETCore.App.Ref","version":"[10.0.15, 10.0.15]"},
             {"name":"Microsoft.WindowsDesktop.App.Ref","version":"[10.0.15, 10.0.15]"}]
            """ : "[]";
        using var assets = JsonDocument.Parse($$$$$"""
            {"project":{"frameworks":{"net10.0-windows7.0":{
              "downloadDependencies":{{{{{downloads}}}}},
              "frameworkReferences":{"Microsoft.NETCore.App":{},"Microsoft.WindowsDesktop.App.{{{{{profile}}}}}":{}}
            }}}}
            """);
        var paths = NuGetFrameworkPackResolver.Resolve(assets.RootElement, "net10.0-windows7.0", [_root], _root);
        Assert.Equal(new[] { expected, "Shared.dll", "System.Runtime.dll" }, paths.Select(Path.GetFileName).Order(StringComparer.Ordinal));
    }

    private void WriteAssembly(params string[] parts)
    {
        var dir = Path.Combine(_root, Path.Combine(parts));
        Directory.CreateDirectory(dir);
        File.WriteAllBytes(Path.Combine(dir, "Example.dll"), []);
    }

    public void Dispose() => Directory.Delete(_root, recursive: true);
}
