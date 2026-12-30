using Mono.Cecil;

namespace Raven.CodeAnalysis.Tests;

public partial class TargetCoreSelectionTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("net11.0")]
    [InlineData("net11.0-windows")]
    public async Task CompilerDriverKeepsProjectTargetReferencesIsolated(string framework)
    {
        var compiler = Path.Combine(AppContext.BaseDirectory, "rvnc.dll");
        var dependencies = Path.ChangeExtension(typeof(TargetCoreSelectionTests).Assembly.Location, ".deps.json");
        Assert.True(File.Exists(compiler), "Build the repository compiler before running driver tests.");
        var directory = Path.Combine(Path.GetTempPath(), "raven-target-driver", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(directory);
        try
        {
            var core = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
                .Single(path => Path.GetFileName(path) == "System.Runtime.dll");
            var project = Path.Combine(directory, "Probe.rvnproj");
            File.WriteAllText(project, $$"""
                <Project Sdk="Microsoft.NET.Sdk">
                  <PropertyGroup>
                    <TargetFramework>{{framework}}</TargetFramework>
                    <OutputType>Library</OutputType>
                    <RavenMetadataCoreAssemblyName>System.Runtime</RavenMetadataCoreAssemblyName>
                    <RavenTargetCoreAssemblyName>System.Runtime</RavenTargetCoreAssemblyName>
                    <ImplicitImports>disable</ImplicitImports>
                    <RavenFrameworkProjections>None</RavenFrameworkProjections>
                    <EnableDefaultCompileItems>false</EnableDefaultCompileItems>
                  </PropertyGroup>
                  <ItemGroup>
                    <Compile Include="Main.rvn" />
                    <PackageReference Include="Fixture" Version="1.0.0" />
                    <Reference Include="System.Runtime"><HintPath>{{System.Security.SecurityElement.Escape(core)}}</HintPath></Reference>
                  </ItemGroup>
                </Project>
                """);
            var obj = Directory.CreateDirectory(Path.Combine(directory, "obj"));
            File.WriteAllText(Path.Combine(obj.FullName, "project.assets.json"), $$$"""
                {"targets":{"{{{framework}}}":{}}, "libraries":{}}
                """);

            async Task<(int ExitCode, string Output)> Compile(string outputDirectory)
            {
                var info = new System.Diagnostics.ProcessStartInfo("dotnet")
                {
                    RedirectStandardOutput = true,
                    RedirectStandardError = true,
                    UseShellExecute = false,
                    WorkingDirectory = directory
                };
                foreach (var argument in new[] { "exec", "--depsfile", dependencies, compiler, project, "--framework", "net11.0", "--no-project-restore", "-o", outputDirectory })
                    info.ArgumentList.Add(argument);
                if (framework == "net11.0-windows")
                    info.ArgumentList.Add("--no-framework-references");
                using var process = System.Diagnostics.Process.Start(info)!;
                var stdout = process.StandardOutput.ReadToEndAsync();
                var stderr = process.StandardError.ReadToEndAsync();
                using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(60));
                try { await process.WaitForExitAsync(timeout.Token); }
                catch (OperationCanceledException) { process.Kill(entireProcessTree: true); throw; }
                return (process.ExitCode, await stdout + await stderr);
            }
            File.WriteAllText(Path.Combine(directory, "Main.rvn"), "class Example { static func Echo(value: string) -> string { return value } }");
            var validDirectory = Path.Combine(directory, "valid");
            var valid = await Compile(validDirectory);
            Assert.True(valid.ExitCode == 0, valid.Output);
            using (var image = AssemblyDefinition.ReadAssembly(Path.Combine(validDirectory, "Probe.dll")))
                Assert.All(image.MainModule.AssemblyReferences, reference => Assert.Equal("System.Runtime", reference.Name));

            File.WriteAllText(Path.Combine(directory, "Main.rvn"), "class Example { static func Print() { System.Console.WriteLine(42) } }");
            var invalidDirectory = Path.Combine(directory, "invalid");
            var invalid = await Compile(invalidDirectory);
            Assert.NotEqual(0, invalid.ExitCode);
            Assert.False(File.Exists(Path.Combine(invalidDirectory, "Probe.dll")), invalid.Output);
        }
        finally { Directory.Delete(directory, true); }
    }
}
