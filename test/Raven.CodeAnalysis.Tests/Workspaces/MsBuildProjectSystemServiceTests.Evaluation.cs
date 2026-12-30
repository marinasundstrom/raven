using System;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed partial class MsBuildProjectSystemServiceTests
{
    [Trait("Target", "NeoCLR")]
    [Fact]
    public void Evaluate_ExplicitlyClearedTypeOfMappingDisablesPresetContract()
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(path, """
                <Project><PropertyGroup>
                  <RavenTargetPlatform>NeoCLR</RavenTargetPlatform>
                  <RavenTypeOfAssemblyName></RavenTypeOfAssemblyName>
                  <RavenTypeOfInfoType></RavenTypeOfInfoType>
                  <RavenTypeOfContextType></RavenTypeOfContextType>
                </PropertyGroup></Project>
                """);
            var options = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default).CompilationOptions;
            Assert.Null(options.RuntimeTypeOfContract);
            Assert.Equal(TargetPlatform.NeoCLR, options.TargetPlatform);
            Assert.Equal(CompilationOptions.NeoCLR.RuntimeUnitContract, options.RuntimeUnitContract);
        }
        finally { DeleteDirectoryIfExists(root); }
    }

    [Trait("Target", "NeoCLR")]
    [Fact]
    public void Evaluate_NeoClrExplicitOverridesPreserveOtherProfileDefaults()
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(path, """
                <Project><PropertyGroup>
                  <RavenTargetPlatform>NeoCLR</RavenTargetPlatform>
                  <RavenHeapAsyncStateMachines>false</RavenHeapAsyncStateMachines>
                  <RavenIterationAcquisitionMethod>Open</RavenIterationAcquisitionMethod>
                  <RavenTypeOfContextType>Custom.Context</RavenTypeOfContextType>
                  <RavenMetadataCoreAssemblyName>Other.Core</RavenMetadataCoreAssemblyName>
                </PropertyGroup></Project>
                """);
            var options = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default).CompilationOptions;
            Assert.False(options.UseHeapAsyncStateMachines);
            Assert.True(options.UseGraphemeChar);
            Assert.Equal("NeoCLR.CoreProbe", options.RuntimeIterationContract!.AssemblyName);
            Assert.Equal("Open", options.RuntimeIterationContract.AcquisitionMethod);
            Assert.Equal("System.Array`1", options.RuntimeIterationContract.ArrayShapeTypeName);
            Assert.Equal("Custom.Context", options.RuntimeTypeOfContract!.ContextTypeName);
            Assert.Equal("NeoCLR.CoreProbe", options.RuntimeTypeOfContract.AssemblyName);
            Assert.Equal("Other.Core", options.MetadataImportOptions!.CoreAssemblyName);
            var compilation = Compilation.Create("InvalidMix", [], [], options);
            Assert.Equal("RAVT003", Assert.Single(compilation.GetDiagnostics()).Id);
        }
        finally { DeleteDirectoryIfExists(root); }
    }

    [Trait("Target", "NeoCLR")]
    [Theory]
    [InlineData("UnknownPlatform")]
    [InlineData("Typo")]
    [InlineData("0")]
    [InlineData("123")]
    [InlineData("DotNet, DotNet")]
    public void Evaluate_UnsupportedPlatformReportsPropertyAndValue(string platform)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(path, $"<Project><PropertyGroup><RavenTargetPlatform>{platform}</RavenTargetPlatform></PropertyGroup></Project>");
            var exception = Assert.Throws<InvalidDataException>(
                () => MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default));
            Assert.Contains($"RavenTargetPlatform '{platform}'", exception.Message);
            Assert.Contains("Supported values: DotNet, NeoCLR", exception.Message);
        }
        finally { DeleteDirectoryIfExists(root); }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void Evaluate_DoesNotExposeSdkImplicitCoreFrameworkReference()
    {
        var root = CreateTempDirectory();
        try
        {
            var projectPath = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(projectPath, """
                <Project Sdk="Microsoft.NET.Sdk">
                  <PropertyGroup>
                    <TargetFramework>net10.0</TargetFramework>
                  </PropertyGroup>
                </Project>
                """);

            MsBuildLocatorRegistration.EnsureRegistered();
            var evaluation = MsBuildProjectEvaluator.Evaluate(
                projectPath,
                RavenProjectConventions.Default);

            Assert.DoesNotContain(
                evaluation.FrameworkReferences,
                reference => string.Equals(
                    reference.Name,
                    "Microsoft.NETCore.App",
                    StringComparison.OrdinalIgnoreCase));
        }
        finally
        {
            DeleteDirectoryIfExists(root);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void Evaluate_UsesRequestedConfigurationAndTargetFramework()
    {
        var root = CreateTempDirectory();
        try
        {
            var releasePath = Path.Combine(root, "release.rvn");
            var debugPath = Path.Combine(root, "debug.rvn");
            File.WriteAllText(releasePath, "class ReleaseSource { }");
            File.WriteAllText(debugPath, "class DebugSource { }");

            var projectPath = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(projectPath, """
                <Project Sdk="Microsoft.NET.Sdk">
                  <PropertyGroup>
                    <TargetFrameworks>net9.0;net10.0</TargetFrameworks>
                    <EnableDefaultCompileItems>false</EnableDefaultCompileItems>
                  </PropertyGroup>
                  <ItemGroup>
                    <Compile Include="release.rvn" Condition="'$(Configuration)' == 'Release' and '$(TargetFramework)' == 'net10.0'" />
                    <Compile Include="debug.rvn" Condition="'$(Configuration)' == 'Debug'" />
                  </ItemGroup>
                </Project>
                """);

            MsBuildLocatorRegistration.EnsureRegistered();
            var evaluation = MsBuildProjectEvaluator.Evaluate(
                projectPath,
                RavenProjectConventions.Default,
                requestedTargetFramework: "net10.0",
                requestedConfiguration: "Release");

            Assert.Equal("Release", evaluation.Configuration);
            Assert.Equal("net10.0", evaluation.TargetFramework);
            Assert.Contains(evaluation.Documents, document => PathsEqual(document.FilePath, releasePath));
            Assert.DoesNotContain(evaluation.Documents, document => PathsEqual(document.FilePath, debugPath));
            Assert.Equal(
                Path.Combine(root, "obj", "Release", "net10.0", "raven", "generated"),
                evaluation.GeneratedSourceDirectory);
        }
        finally
        {
            DeleteDirectoryIfExists(root);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void Evaluate_ProjectsMacroOptionsIntoParseOptions()
    {
        var root = CreateTempDirectory();
        try
        {
            var projectPath = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(projectPath, """
                <Project Sdk="Microsoft.NET.Sdk">
                  <PropertyGroup>
                    <TargetFramework>net10.0</TargetFramework>
                  </PropertyGroup>
                  <ItemGroup>
                    <MacroOption Include="sample.theme" Value="light" />
                    <MacroOption Include="sample.theme" Value="dark" />
                    <MacroOption Include="sample.scope" Value="b-sample" />
                  </ItemGroup>
                </Project>
                """);

            MsBuildLocatorRegistration.EnsureRegistered();
            var evaluation = MsBuildProjectEvaluator.Evaluate(
                projectPath,
                RavenProjectConventions.Default);

            Assert.Equal("dark", evaluation.ParseOptions.Features["sample.theme"]);
            Assert.Equal("b-sample", evaluation.ParseOptions.Features["sample.scope"]);
        }
        finally
        {
            DeleteDirectoryIfExists(root);
        }
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void Evaluate_RavenMacroProjectItem_ReportsProjectReferenceMigration()
    {
        var root = CreateTempDirectory();
        try
        {
            MsBuildLocatorRegistration.EnsureRegistered();
            var projectPath = Path.Combine(root, "App.rvnproj");
            File.WriteAllText(projectPath, """
                <Project Sdk="Microsoft.NET.Sdk">
                  <PropertyGroup>
                    <TargetFramework>net10.0</TargetFramework>
                  </PropertyGroup>
                  <ItemGroup>
                    <RavenMacro Include="Macros.rvnproj" />
                  </ItemGroup>
                </Project>
                """);

            var exception = Assert.Throws<InvalidDataException>(
                () => MsBuildProjectEvaluator.Evaluate(projectPath, RavenProjectConventions.Default));

            Assert.Contains("no longer supported", exception.Message, StringComparison.Ordinal);
            Assert.Contains("ProjectReference", exception.Message, StringComparison.Ordinal);
            Assert.Contains("RavenCompilerPlugin", exception.Message, StringComparison.Ordinal);
        }
        finally
        {
            DeleteDirectoryIfExists(root);
        }
    }

    [Fact, Trait("Target", "DotNet")]
    public void Evaluate_ResolvesRelativeOutputsAgainstTheProject()
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "Lib.csproj");
            File.WriteAllText(path, """
                <Project><PropertyGroup>
                  <TargetPath>out/$(Configuration)/Lib.dll</TargetPath>
                  <TargetFramework>net11.0</TargetFramework>
                </PropertyGroup></Project>
                """);
            var expected = Path.Combine(root, "out", "Release", "Lib.dll");
            Assert.Equal(expected, MsBuildProjectOutputResolver.ResolveProjectOutputPath(path, requestedConfiguration: "Release"));
            Assert.Equal(Path.GetDirectoryName(expected), MsBuildProjectOutputResolver.ResolveProjectOutputDirectory(path, requestedConfiguration: "Release"));
            Assert.Equal(expected, MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(path, "Release", null));
            File.WriteAllText(path, "<Project><PropertyGroup><Language>Raven</Language><TargetPath>wrong.dll</TargetPath></PropertyGroup></Project>");
            Assert.Null(MsBuildProjectEvaluator.TryResolveReferencedProjectOutputPath(path, "Release", null));
        }
        finally { DeleteDirectoryIfExists(root); }
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void Evaluate_IdentifiesCompilerPluginMarkersAndResources(bool marked)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        var root = CreateTempDirectory();
        try
        {
            var path = Path.Combine(root, "App.rvnproj");
            var sourcePath = Path.Combine(root, "plugin.cs");
            File.WriteAllText(sourcePath, marked
                ? "[assembly: Raven.CodeAnalysis.Macros.RavenCompilerPluginAttribute(typeof(Plugin))]"
                : "// [assembly: RavenCompilerPlugin(typeof(Plugin))]");
            File.WriteAllText(path, """
                <Project>
                  <PropertyGroup><RootNamespace>MyApp</RootNamespace></PropertyGroup>
                  <ItemGroup>
                    <Compile Include="plugin.cs" />
                    <EmbeddedResource Include="data.bin" Access="Private" Link="assets/data.bin" />
                    <RavenConstant Include="Mode" Value="first" />
                    <RavenConstant Include="Mode" Value="last" />
                  </ItemGroup>
                </Project>
                """);
            var result = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default);
            Assert.Equal(marked, result.IsCompilerPlugin);
            Assert.Contains(sourcePath, result.EvaluationInputPaths);
            var resource = Assert.Single(result.EmbeddedResources);
            Assert.Equal("MyApp.assets.data.bin", resource.ResourceName);
            Assert.False(resource.IsPublic);
            Assert.Equal("last", result.CompilationOptions.ExternalConstantValues["Mode"]);
            Assert.Equal(TargetPlatform.DotNet, result.CompilationOptions.TargetPlatform);
        }
        finally { DeleteDirectoryIfExists(root); }
    }

    private static string CreateTempDirectory()
    {
        var directory = Path.Combine(Path.GetTempPath(), "raven-msbuild-project-system-tests", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(directory);
        return directory;
    }

    private static void DeleteDirectoryIfExists(string path)
    {
        if (!Directory.Exists(path))
            return;

        Directory.Delete(path, recursive: true);
    }

    private static bool PathsEqual(string? left, string? right)
    {
        if (string.IsNullOrWhiteSpace(left) || string.IsNullOrWhiteSpace(right))
            return false;

        return string.Equals(
            left.Replace('\\', '/'),
            right.Replace('\\', '/'),
            StringComparison.OrdinalIgnoreCase);
    }
}
