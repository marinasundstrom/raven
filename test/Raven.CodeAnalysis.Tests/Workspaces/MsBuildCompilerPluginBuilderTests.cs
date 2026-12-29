using System;
using System.IO;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "DotNet")]
public sealed class MsBuildCompilerPluginBuilderTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory();

    [Fact]
    public void RebuildChecksOutputBeforeEnumeratingInputsAndStopsAtFirstNewerFile()
    {
        var path = InRoot("Plugin.rvnproj");
        var output = InRoot("Plugin.dll");
        File.WriteAllText(path, "");
        Assert.True(MsBuildCompilerPluginBuilder.NeedsRebuild(path, output, UnexpectedInputs()));
        File.WriteAllBytes(output, []);
        Assert.True(MsBuildCompilerPluginBuilder.NeedsRebuild(path, output, UnexpectedInputs()));
        File.WriteAllBytes(output, [1]);
        var older = File.GetLastWriteTimeUtc(output).AddMinutes(-1);
        File.SetLastWriteTimeUtc(path, older);
        Assert.False(MsBuildCompilerPluginBuilder.NeedsRebuild(path, output, [null, "", InRoot("Missing"), path]));
        var source = InRoot("Source.rvn");
        File.WriteAllText(source, "");
        File.SetLastWriteTimeUtc(source, older.AddMinutes(2));
        Assert.True(MsBuildCompilerPluginBuilder.NeedsRebuild(path, output, new[] { source }.Concat(UnexpectedInputs())));

        static System.Collections.Generic.IEnumerable<string> UnexpectedInputs()
        {
            yield return Throw();
            static string Throw() => throw new InvalidOperationException("Unexpected input traversal");
        }
    }

    [Fact]
    public void BuildsLibraryAndSkipsOpeningAnUpToDatePlugin()
    {
        var path = WriteProject("Plugin.rvnproj");
        var evaluation = Evaluate(path);
        var output = MsBuildCompilerPluginBuilder.BuildRaven(path, evaluation, "net10.0", framework =>
        {
            Assert.Equal("net11.0", framework);
            return CreateProject(path, "public class Plugin { }");
        });
        Assert.Equal(evaluation.OutputPath, output);
        Assert.Equal("Plugin", AssemblyName.GetAssemblyName(output).Name);
        Assert.True(File.Exists(Path.ChangeExtension(output, ".pdb")));
        Assert.Equal(output, MsBuildCompilerPluginBuilder.BuildRaven(path, evaluation, "net10.0",
            _ => throw new InvalidOperationException("Unexpected rebuild")));
    }

    [Fact]
    public void FailedRebuildKeepsPublishedFilesAndCleansUpTemporaryFiles()
    {
        var path = WriteProject("Plugin.rvnproj");
        var evaluation = Evaluate(path);
        var output = evaluation.OutputPath;
        var symbols = Path.ChangeExtension(output, ".pdb");
        var directory = Path.GetDirectoryName(output)!;
        Directory.CreateDirectory(directory);
        File.WriteAllText(output, "previous");
        File.WriteAllText(symbols, "symbols");
        File.SetLastWriteTimeUtc(output, File.GetLastWriteTimeUtc(path).AddMinutes(-1));
        var error = Assert.Throws<InvalidOperationException>(() =>
            MsBuildCompilerPluginBuilder.BuildRaven(path, evaluation, "net11.0", _ => CreateProject(path, "class {")));
        Assert.Contains(path, error.Message);
        Assert.Contains("RAV", error.Message);
        Assert.Equal("previous", File.ReadAllText(output));
        Assert.Equal("symbols", File.ReadAllText(symbols));
        Assert.Empty(Directory.GetFiles(directory, "*.tmp"));
    }

    [Theory]
    [InlineData("class Plain { }", false)]
    [InlineData("let result = example!()", true)]
    public void PrunesUnavailableMacroAndItsMetadataWithoutChangingTheOriginal(string source, bool usesMacro)
    {
        var path = InRoot("Plugin.rvnproj");
        var missing = InRoot("Missing.dll");
        var project = CreateProject(path, source);
        var available = new MacroReference(new ExampleMacro());
        var solution = project.Solution.AddMacroReference(project.Id, available)
            .AddMacroReference(project.Id, MacroReference.CreateFromFile(missing))
            .WithMetadataReferences(project.Id, [.. project.MetadataReferences, MetadataReference.CreateFromFile(missing)]);
        var original = solution.GetProject(project.Id)!;
        var prepared = MsBuildCompilerPluginBuilder.PrepareProject(original);
        if (usesMacro)
            Assert.Same(available, Assert.Single(prepared.MacroReferences));
        else
            Assert.Empty(prepared.MacroReferences);
        Assert.Single(prepared.MetadataReferences);
        Assert.Equal(2, original.MacroReferences.Count);
        Assert.Equal(2, original.MetadataReferences.Count);
    }

    [Fact]
    public void ManagedBuildResolvesOutputAndReportsCompilerErrors()
    {
        var path = WriteProject("Plugin.csproj");
        var source = InRoot("Plugin.cs");
        File.WriteAllText(source, "public class Plugin { }");
        var evaluation = Evaluate(path);
        var output = MsBuildCompilerPluginBuilder.BuildManaged(path, evaluation);
        Assert.Equal("Plugin", AssemblyName.GetAssemblyName(output).Name);
        File.WriteAllText(source, "#error failed-plugin");
        var error = Assert.Throws<InvalidOperationException>(() => MsBuildCompilerPluginBuilder.BuildManaged(path, evaluation));
        Assert.Contains(path, error.Message);
        Assert.Contains("failed-plugin", error.Message);
    }

    private sealed class ExampleMacro : IMacroDefinition;

    private string WriteProject(string name)
    {
        var path = InRoot(name);
        File.WriteAllText(path, """
            <Project Sdk="Microsoft.NET.Sdk">
              <PropertyGroup>
                <TargetFramework>net11.0</TargetFramework>
                <OutputType>Library</OutputType>
                <NuGetAudit>false</NuGetAudit>
              </PropertyGroup>
            </Project>
            """);
        return path;
    }

    private static MsBuildProjectEvaluationResult Evaluate(string path)
    {
        MsBuildLocatorRegistration.EnsureRegistered();
        return MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default);
    }

    private static Project CreateProject(string path, string source)
    {
        var workspace = new AdhocWorkspace();
        return workspace.CurrentSolution.AddProject("Plugin", path, "Plugin").Projects.Single()
            .WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .WithMetadataReferences([MetadataReference.CreateFromFile(typeof(object).Assembly.Location)])
            .AddDocument("Source.rvn", SourceText.From(source)).Project;
    }

    private string InRoot(string name) => Path.Combine(_root.FullName, name);

    public void Dispose() => _root.Delete(recursive: true);
}
