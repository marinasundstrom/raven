using System;
using System.Diagnostics;
using System.IO;
using System.IO.Compression;
using System.Linq;

using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public sealed partial class ProjectFileNuGetReferenceTests
{
    [Trait("Target", "DotNet")]
    [Fact]
    public void ClearInheritedMsBuildEnvironment_RemovesPinnedSdkPaths()
    {
        var startInfo = new ProcessStartInfo();
        var pinnedVariables = new[]
        {
            "MSBUILD_EXE_PATH",
            "MSBuildExtensionsPath",
            "MSBuildExtensionsPath32",
            "MSBuildExtensionsPath64",
            "MSBuildSDKsPath",
            "DOTNET_MSBUILD_SDK_RESOLVER_CLI_DIR",
            "DOTNET_MSBUILD_SDK_RESOLVER_SDKS_DIR",
            "DOTNET_MSBUILD_SDK_RESOLVER_SDKS_VER"
        };
        foreach (var variable in pinnedVariables)
            startInfo.Environment[variable] = Path.Combine("pinned", variable);
        startInfo.Environment["NUGET_PACKAGES"] = "packages";

        NuGetPackageResolver.ClearInheritedMsBuildEnvironment(startInfo);

        foreach (var variable in pinnedVariables)
            Assert.False(startInfo.Environment.ContainsKey(variable));
        Assert.Equal("packages", startInfo.Environment["NUGET_PACKAGES"]);
    }

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData("1.0.0", true)]
    [InlineData("[1.0.0]", true)]
    [InlineData("[1.0.0, 2.0.0)", true)]
    [InlineData("(1.0.0, 2.0.0]", false)]
    [InlineData("(, 1.0.0)", false)]
    public void GlobalCache_OnlyUsesAnIncludedLowerBound(string version, bool resolves)
    {
        WithPackageFolder((project, cache) =>
        {
            var lib = InstallAsset(cache, "lib", "Package.dll");
            var resolution = NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", version)], [], false);

            if (resolves)
                Assert.Equal(lib, Assert.Single(resolution.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
            else
                Assert.Empty(resolution.MetadataReferences);
        });
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void GlobalCache_SeparatesCompileMacroAndAnalyzerAssemblies()
    {
        WithPackageFolder((project, cache) =>
        {
            var reference = InstallAsset(cache, "ref", "Example.dll");
            var implementation = InstallAsset(cache, "lib", "Example.dll");
            File.WriteAllBytes(implementation, EmitPackageMacroAssembly("Example"));
            var analyzer = InstallAsset(cache, "analyzers", "Analyzer.dll");
            var resolution = NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", "1.0.0")], [], false);

            Assert.Equal(reference, Assert.Single(resolution.MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
            Assert.Equal(implementation, Assert.Single(resolution.MacroReferences).Display);
            Assert.Equal(analyzer, Assert.Single(resolution.AnalyzerReferencePaths));
        });
    }

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData("<package><dependencies><dependency id='Other'/></dependencies></package>")]
    [InlineData("<invalid")]
    public void GlobalCache_DoesNotReturnIncompletePackageGraphs(string manifest)
    {
        WithPackageFolder((project, cache) =>
        {
            InstallAsset(cache, "lib", "Example.dll");
            File.WriteAllText(Path.Combine(cache, "example", "1.0.0", "example.nuspec"), manifest);
            var resolution = NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", "1.0.0")], [], false);
            Assert.Empty(resolution.MetadataReferences);
        });
    }

    [Trait("Target", "DotNet")]
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void Restore_UsesLocalSourceAndCleansScratchDirectory(bool available)
    {
        WithPackageFolder((project, cache) =>
        {
            var root = Path.GetDirectoryName(project)!;
            var feed = Directory.CreateDirectory(Path.Combine(root, "feed"));
            File.WriteAllText(Path.Combine(root, "NuGet.Config"), """
                <configuration><packageSources><clear/><add key="local" value="feed"/></packageSources></configuration>
                """);
            if (available)
            {
                using var package = ZipFile.Open(Path.Combine(feed.FullName, "Example.1.0.0.nupkg"), ZipArchiveMode.Create);
                using (var writer = new StreamWriter(package.CreateEntry("Example.nuspec").Open()))
                    writer.Write("""
                        <package><metadata><id>Example</id><version>1.0.0</version>
                        <authors>Test</authors><description>Local test package</description></metadata></package>
                        """);
                package.CreateEntryFromFile(typeof(object).Assembly.Location, $"lib/{TestTargetFramework.Default}/Example.dll");
            }

            NuGetPackageResolver.PackageResolutionResult Resolve() => NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", "1.0.0")], [], true);
            if (available)
            {
                var reference = Assert.Single(Resolve().MetadataReferences.OfType<PortableExecutableReference>());
                Assert.Equal(Path.Combine(cache, "example", "1.0.0", "lib", TestTargetFramework.Default, "Example.dll"), reference.FilePath);
            }
            else
            {
                var failure = Assert.Throws<InvalidOperationException>(() => Resolve());
                Assert.Contains("NuGet restore failed", failure.Message);
                Assert.Contains("Example", failure.Message);
            }

            Assert.Empty(Directory.EnumerateFileSystemEntries(Path.Combine(root, ".raven", "nuget-restore")));
        });
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void GlobalCache_MissingMacroDependencyRequiresRestore()
    {
        WithPackageFolder((project, cache) =>
        {
            var implementation = InstallAsset(cache, "lib", "Example.dll");
            var dependency = Path.Combine(cache, "OutsidePackage.dll");
            File.WriteAllBytes(dependency, EmitPackageMacroDependencyAssembly());
            File.WriteAllBytes(implementation, EmitPackageMacroAssembly(
                "Example", "PackageMacroDependency.GetExpressionText()", MetadataReference.CreateFromFile(dependency)));

            var resolution = NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", "1.0.0")], [], false);
            Assert.Empty(resolution.MetadataReferences);
            Assert.Empty(resolution.MacroReferences);
        });
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void GlobalCache_UsesFreshAssetsAndSkipsStaleAssets()
    {
        WithPackageFolder((project, cache) =>
        {
            var lib = InstallAsset(cache, "lib", "Example.dll");
            var folder = Directory.CreateDirectory(Path.Combine(Path.GetDirectoryName(project)!, "obj"));
            var assets = Path.Combine(folder.FullName, "project.assets.json");
            File.WriteAllText(assets, $$$"""{"targets":{"{{{TestTargetFramework.Default}}}":{}},"libraries":{}}""");
            var timestamp = File.GetLastWriteTimeUtc(project);
            File.SetLastWriteTimeUtc(assets, timestamp.AddMinutes(1));

            NuGetPackageResolver.PackageResolutionResult Resolve() => NuGetPackageResolver.ResolveInFolder(
                project, cache, TestTargetFramework.Default, [new("Example", "1.0.0")], [], false);
            Assert.Empty(Resolve().MetadataReferences);
            File.SetLastWriteTimeUtc(assets, timestamp.AddMinutes(-1));
            Assert.Equal(lib, Assert.Single(Resolve().MetadataReferences.OfType<PortableExecutableReference>()).FilePath);
        });
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void NoReferences_ReturnsEmptyWithoutRestoring()
    {
        var result = NuGetPackageResolver.ResolveReferences("Missing.rvnproj", TestTargetFramework.Default, [], []);
        Assert.Empty(result.MetadataReferences);
        Assert.Empty(result.MacroReferences);
        Assert.Empty(result.AnalyzerReferencePaths);
    }

    private static string InstallAsset(string cache, string group, string file)
    {
        var folder = Directory.CreateDirectory(Path.Combine(cache, "example", "1.0.0", group,
            group == "analyzers" ? "dotnet" : TestTargetFramework.Default));
        var path = Path.Combine(folder.FullName, file);
        File.Copy(typeof(object).Assembly.Location, path);
        return path;
    }

    private static void WithPackageFolder(Action<string, string> test)
    {
        var root = Directory.CreateTempSubdirectory();
        try
        {
            var project = Path.Combine(root.FullName, "App.rvnproj");
            File.WriteAllText(project, "<Project />");
            test(project, Path.Combine(root.FullName, "packages"));
        }
        finally
        {
            root.Delete(recursive: true);
        }
    }
}
