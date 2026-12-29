using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ProjectInfoContractTests
{
    private static readonly ProjectId Id = ProjectId.CreateNew(SolutionId.CreateNew());

    private static ProjectInfo Create()
    {
        var document = DocumentInfo.Create(DocumentId.CreateNew(Id), "a.rvn", SourceText.From("let x = 1"));
        return new ProjectInfo(new ProjectInfo.ProjectAttributes(Id, "App", VersionStamp.Create()), [document],
            [new ProjectReference(ProjectId.CreateNew(Id.SolutionId))],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            [new MacroReference(typeof(ProjectInfoContractTests).Assembly)],
            [new AnalyzerReference(typeof(ProjectInfoContractTests).Assembly)],
            "app.rvnproj", "net11.0", new CompilationOptions(OutputKind.ConsoleApplication), "AppAssembly",
            new ProjectDocumentationOptions(GenerateXmlDocumentation: true),
            [new GeneratorReference(typeof(ProjectInfoContractTests).Assembly)],
            new ParseOptions(), "gen", [new ProjectResourceInfo("a.txt", "a")])
        {
            DefaultNamespace = "My.App"
        };
    }

    [Theory]
    [InlineData("Documents")]
    [InlineData("Version")]
    [InlineData("ProjectReferences")]
    [InlineData("MetadataReferences")]
    [InlineData("MacroReferences")]
    [InlineData("AnalyzerReferences")]
    [InlineData("GeneratorReferences")]
    [InlineData("CompilationOptions")]
    [InlineData("ParseOptions")]
    [InlineData("TargetFramework")]
    [InlineData("DocumentationOptions")]
    [InlineData("CompilerGeneratedFilesOutputPath")]
    [InlineData("EmbeddedResources")]
    public void UpdatesReplaceOnlyRequestedState(string change)
    {
        var original = Create();
        var updated = change switch
        {
            "Documents" => original.WithDocuments([]),
            "Version" => original.WithVersion(original.Version.GetNewerVersion()),
            "ProjectReferences" => original.WithProjectReferences([]),
            "MetadataReferences" => original.WithMetadataReferences([]),
            "MacroReferences" => original.WithMacroReferences([]),
            "AnalyzerReferences" => original.WithAnalyzerReferences([]),
            "GeneratorReferences" => original.WithGeneratorReferences([]),
            "CompilationOptions" => original.WithCompilationOptions(null),
            "ParseOptions" => original.WithParseOptions(null),
            "TargetFramework" => original.WithTargetFramework(null),
            "DocumentationOptions" => original.WithDocumentationOptions(null),
            "CompilerGeneratedFilesOutputPath" => original.WithCompilerGeneratedFilesOutputPath(null),
            "EmbeddedResources" => original.WithEmbeddedResources([]),
            _ => throw new ArgumentOutOfRangeException(nameof(change))
        };

        Assert.Equal("My.App", updated.DefaultNamespace);
        Assert.Equal(Id, updated.Id);
        Assert.Equal("App", updated.Name);
        Assert.Equal("app.rvnproj", updated.FilePath);
        Assert.Equal("AppAssembly", updated.AssemblyName);
        Assert.Equal(change == "Version", updated.Version > original.Version);
        Assert.Equal(change == "Documents", updated.Documents.IsEmpty);
        Assert.Equal(change == "ProjectReferences", updated.ProjectReferences.IsEmpty);
        Assert.Equal(change == "MetadataReferences", updated.MetadataReferences.IsEmpty);
        Assert.Equal(change == "MacroReferences", updated.MacroReferences.IsEmpty);
        Assert.Equal(change == "AnalyzerReferences", updated.AnalyzerReferences.IsEmpty);
        Assert.Equal(change == "GeneratorReferences", updated.GeneratorReferences.IsEmpty);
        Assert.Equal(change == "EmbeddedResources", updated.EmbeddedResources.IsEmpty);
        Assert.Same(change == "CompilationOptions" ? null : original.CompilationOptions, updated.CompilationOptions);
        Assert.Same(change == "DocumentationOptions" ? null : original.DocumentationOptions, updated.DocumentationOptions);
        Assert.Equal(change == "TargetFramework" ? null : "net11.0", updated.TargetFramework);
        Assert.Equal(change == "CompilerGeneratedFilesOutputPath" ? null : "gen", updated.CompilerGeneratedFilesOutputPath);
        if (change == "ParseOptions")
        {
            Assert.Null(updated.ParseOptions);
            Assert.True(updated.Documents[0].Version > original.Documents[0].Version);
            Assert.Equal(original.Documents[0].Id, updated.Documents[0].Id);
        }
        else
        {
            Assert.Same(original.ParseOptions, updated.ParseOptions);
            if (change != "Documents")
                Assert.Same(original.Documents[0], updated.Documents[0]);
        }
    }

    [Fact]
    public void ConstructionSnapshotsMutableInputs()
    {
        var features = new Dictionary<string, string> { ["flag"] = "on" };
        var options = new ParseOptions { Features = features };
        var docs = Create().Documents.ToList();
        var project = new ProjectInfo(Create().Attributes, docs, parseOptions: options);
        var replacement = project.WithParseOptions(options);
        docs.Clear();
        features.Clear();
        Assert.Single(project.Documents);
        Assert.Equal("on", project.ParseOptions!.Features["flag"]);
        Assert.Equal("on", replacement.ParseOptions!.Features["flag"]);
        Assert.Empty(project.GeneratorReferences);
        Assert.Empty(project.ProjectReferences);
        Assert.Empty(project.AnalyzerReferences);
        Assert.Empty(project.MacroReferences);
        Assert.Empty(project.MetadataReferences);
        Assert.Empty(project.EmbeddedResources);
    }

    [Fact]
    public void SolutionCopiesProjectListAndPreservesAttributes()
    {
        var project = Create();
        var items = new List<ProjectInfo> { project };
        var attributes = new SolutionInfo.SolutionAttributes(Id.SolutionId, "app.sln", VersionStamp.Create());
        var solution = new SolutionInfo(attributes, items);
        items.Clear();
        var empty = solution.WithProjects(items);
        var next = solution.WithVersion(solution.Version.GetNewerVersion());
        Assert.Empty(empty.Projects);
        Assert.Same(attributes, empty.Attributes);
        Assert.Same(project, Assert.Single(solution.Projects));
        Assert.Same(project, Assert.Single(next.Projects));
        Assert.Equal(Id.SolutionId, next.Id);
        Assert.Equal("app.sln", next.FilePath);
        Assert.True(next.Version > solution.Version);
    }

    [Fact]
    public void ProjectReferencesIdentifyTheReferencedProject()
    {
        var first = new ProjectReference(projectId: Id);
        var second = new ProjectReference(Id);
        Assert.Equal(first, second);
        Assert.True(first == second);
        Assert.Single(new HashSet<ProjectReference> { first, second });
        Assert.NotEqual(first, new ProjectReference(ProjectId.CreateNew(Id.SolutionId)));
    }

    [Fact]
    public void DocumentationDefaultsAreOptIn()
    {
        var options = new ProjectDocumentationOptions();
        Assert.False(options.GenerateXmlDocumentation);
        Assert.False(options.GenerateMarkdownDocumentation);
        Assert.False(options.GenerateXmlDocumentationFromMarkdownComments);
        Assert.Null(options.XmlDocumentationFile);
        Assert.Null(options.MarkdownDocumentationOutputPath);
        Assert.Equal(new ProjectDocumentationOptions(GenerateMarkdownDocumentation: true),
            options with { GenerateMarkdownDocumentation = true });
    }
}
