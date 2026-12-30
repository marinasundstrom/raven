using System;
using System.IO;
using System.Linq;
using System.Xml.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class MsBuildProjectWriterTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory();

    [Trait("Target", "DotNet")]
    [Fact]
    public void SavingExplicitGlobsOnlyAddsSourcesOutsideTheirCoverage()
    {
        var path = FileInRoot("App.rvnproj");
        File.WriteAllText(path, """
            <Project>
              <PropertyGroup><EnableDefaultCompileItems>false</EnableDefaultCompileItems></PropertyGroup>
              <ItemGroup><Compile Include="src/**/*.rvn" Exclude="src/Skip.rvn" /></ItemGroup>
            </Project>
            """);
        var project = CreateProject(path);
        foreach (var source in new[] { "src/nested/Inside.rvn", "src/Skip.rvn", "Outside.rvn" })
            project = project.AddDocument(Path.GetFileName(source), SourceText.From(""), source).Project;

        MsBuildProjectWriter.Save(project, path, false);
        MsBuildProjectWriter.Save(project, path, false);

        var items = XDocument.Load(path).Descendants("Compile").ToArray();
        Assert.Equal(3, items.Length);
        Assert.Equal("src/Skip.rvn", Assert.Single(items.Attributes("Exclude")).Value);
        var includes = items.Attributes("Include").Select(attribute => attribute.Value).ToArray();
        Assert.Contains("src/**/*.rvn", includes);
        Assert.Contains(Path.Combine("src", "Skip.rvn"), includes);
        Assert.Contains("Outside.rvn", includes);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void ExplicitItemsKeepLinksAndUseTheWrittenFileName()
    {
        var path = FileInRoot("App.rvnproj");
        File.WriteAllText(path, """
            <Project xmlns="http://schemas.microsoft.com/developer/msbuild/2003">
              <PropertyGroup><EnableDefaultCompileItems>false</EnableDefaultCompileItems></PropertyGroup>
              <ItemGroup>
                <Compile Include="src\Existing.rvn"><Link>Linked.rvn</Link></Compile>
                <Compile Include="Stale.rvn" />
                <Compile Include="Other.cs" />
                <None Include="Notes.txt" />
              </ItemGroup>
            </Project>
            """);
        var project = CreateProject(path);
        project = project.AddDocument("Existing.rvn", SourceText.From("class Existing {}"), Path.Combine("src", "Existing.rvn")).Project;
        project = project.AddDocument("Legacy.rav", SourceText.From("class Legacy {}")).Project;
        project = project.AddDocument("Generated.rvn", SourceText.From("ignored"), FileInRoot("obj/App.Prelude.g.rvn")).Project;
        project = project.AddDocument("Notes.txt", SourceText.From("ignored")).Project;
        MsBuildProjectWriter.Save(project, path, false);
        MsBuildProjectWriter.Save(project, path, false);

        var root = XDocument.Load(path).Root!;
        var ns = root.Name.Namespace;
        var items = root.Descendants(ns + "Compile").ToArray();
        Assert.Equal(3, items.Length);
        Assert.Equal("Linked.rvn", Assert.Single(root.Descendants(ns + "Link")).Value);
        Assert.Contains(items, item => (string?)item.Attribute("Include") == "Legacy.rav");
        Assert.Contains(items, item => (string?)item.Attribute("Include") == "Other.cs");
        Assert.Equal("class Existing {}", File.ReadAllText(FileInRoot("src/Existing.rvn")));
        Assert.Equal("class Legacy {}", File.ReadAllText(FileInRoot("Legacy.rav")));
        Assert.False(File.Exists(FileInRoot("obj/App.Prelude.g.rvn")));
        Assert.False(File.Exists(FileInRoot("Notes.txt")));
        Assert.Single(root.Descendants(ns + "None"));
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void SavingTwicePreservesOnePluginReferenceAndItsMetadata()
    {
        var path = FileInRoot("App.rvnproj");
        var plugin = FileInRoot("Plugin.csproj");
        File.WriteAllText(path, """
            <Project><ItemGroup>
              <ProjectReference Include="Plugin.csproj" PrivateAssets="all" />
            </ItemGroup></Project>
            """);
        var project = CreateProject(path).AddMacroReference(MacroReference.CreateFromFile(typeof(object).Assembly.Location, plugin));
        MsBuildProjectWriter.Save(project, path, false);
        MsBuildProjectWriter.Save(project, path, false);
        var item = Assert.Single(XDocument.Load(path).Descendants("ProjectReference"));
        Assert.Equal("all", (string?)item.Attribute("PrivateAssets"));
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void LastUnconditionalGroupWinsAndConditionalPropertiesSurvive()
    {
        var path = FileInRoot("App.rvnproj");
        File.WriteAllText(path, """
            <Project>
              <PropertyGroup><AssemblyName>Old</AssemblyName><EnableNullFlowAnalysis>true</EnableNullFlowAnalysis></PropertyGroup>
              <PropertyGroup><AssemblyName>Later</AssemblyName><DocumentationFile>old.xml</DocumentationFile></PropertyGroup>
              <PropertyGroup Condition="'$(Configuration)' == 'Special'"><AssemblyName>Special</AssemblyName></PropertyGroup>
            </Project>
            """);
        var project = CreateProject(path).WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithAllowUnsafe(true).WithAllowGlobalStatements(false)
            .WithDisabledAnalyzers(["B", "A"]).WithEnabledAnalyzers(["C"])
            .WithReturnedValueHandlingMode(ReturnedValueHandlingMode.Full));
        MsBuildProjectWriter.Save(project, path, false);
        var xml = XDocument.Load(path);
        Assert.Equal(new[] { "Old", "App", "Special" }, xml.Descendants("AssemblyName").Select(p => p.Value));
        Assert.Empty(xml.Descendants("EnableNullFlowAnalysis"));
        Assert.Empty(xml.Descendants("DocumentationFile"));
        Assert.Equal("A;B", Assert.Single(xml.Descendants("RavenDisabledAnalyzers")).Value);
        Assert.Equal("C", Assert.Single(xml.Descendants("RavenEnabledAnalyzers")).Value);
        MsBuildLocatorRegistration.EnsureRegistered();
        var result = MsBuildProjectEvaluator.Evaluate(path, RavenProjectConventions.Default);
        Assert.Equal("App", result.AssemblyName);
        Assert.True(result.CompilationOptions.AllowUnsafe);
        Assert.False(result.CompilationOptions.AllowGlobalStatements);
        Assert.Equal(ReturnedValueHandlingMode.Full, result.CompilationOptions.ReturnedValueHandlingMode);
    }

    [Trait("Target", "DotNet")]
    [Fact]
    public void BareFileNameDoesNotRequireADirectoryComponent()
    {
        var name = Guid.NewGuid().ToString("N") + ".rvnproj";
        try
        {
            MsBuildProjectWriter.Save(CreateProject(name), name, false);
            var xml = XDocument.Load(name);
            Assert.Equal("DotNet", Assert.Single(xml.Descendants("RavenTargetPlatform")).Value);
            Assert.Empty(xml.Descendants("Compile"));
        }
        finally
        {
            File.Delete(name);
        }
    }

    [Trait("Target", "NeoCLR")]
    [Fact]
    public void NeoCLRProjectRetainsExplicitMetadataDependencies()
    {
        var path = FileInRoot("App.rvnproj");
        File.WriteAllText(path, """
            <Project>
              <PropertyGroup><RavenMetadataFormat>NeoCLR</RavenMetadataFormat></PropertyGroup>
              <ItemGroup><ProjectReference Include="Core.rvnproj" /></ItemGroup>
            </Project>
            """);
        var project = CreateProject(path).WithCompilationOptions(CompilationOptions.NeoCLR)
            .WithDocumentationOptions(new ProjectDocumentationOptions(true, true, true, "App.xml", "App.docs"));
        MsBuildProjectWriter.Save(project, path, true);
        var xml = XDocument.Load(path);
        Assert.Equal("NeoCLR", Assert.Single(xml.Descendants("RavenTargetPlatform")).Value);
        Assert.Equal("NeoCLR", Assert.Single(xml.Descendants("RavenMetadataFormat")).Value);
        Assert.Equal("App.xml", Assert.Single(xml.Descendants("DocumentationFile")).Value);
        Assert.Equal("App.docs", Assert.Single(xml.Descendants("MarkdownDocumentationOutputPath")).Value);
        Assert.Equal("Core.rvnproj", (string?)Assert.Single(xml.Descendants("ProjectReference")).Attribute("Include"));
    }

    private static Project CreateProject(string path)
    {
        var workspace = new AdhocWorkspace(new HostServices(new SyntaxTreeProvider(), projectSystemService: new Service()));
        return workspace.CurrentSolution.AddProject("App", path, "App").Projects.Single();
    }

    private sealed class Service : IProjectSystemService
    {
        public bool CanOpenProject(string path) => path.EndsWith(".rvnproj", StringComparison.OrdinalIgnoreCase);
        public System.Collections.Generic.IReadOnlyList<string> GetProjectReferencePaths(string path) => [];
        public ProjectId OpenProject(Workspace workspace, string path) => throw new NotSupportedException();
        public void SaveProject(Project project, string path) => throw new NotSupportedException();
    }

    private string FileInRoot(string name) => Path.Combine(_root.FullName, name);

    public void Dispose() => _root.Delete(recursive: true);
}
