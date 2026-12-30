using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class WorkspaceCompilationContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FailedRebuildDoesNotPublishDocumentVersions(bool analysis)
    {
        var sink = new RetrySink();
        var workspace = new AdhocWorkspace(new HostServices(new SyntaxTreeProvider(), workspaceEventSink: sink));
        var project = workspace.CurrentSolution.AddProject("App").Projects.Single();
        var doc = project.AddDocument("A.rvn", SourceText.From("class A {}"));
        workspace.OpenSolution(doc.Solution);
        Compilation Build() => analysis ? workspace.CreateAnalysisCompilation(project.Id) : workspace.GetCompilation(project.Id);
        var original = Build();
        workspace.OpenSolution(doc.Project.AddDocument("B.rvn", SourceText.From("class B {}")).Solution);
        Assert.Throws<InvalidOperationException>(() => Build());
        var rebuilt = Build();
        Assert.NotSame(original, rebuilt);
        Assert.Same(rebuilt, Build());
        Assert.Equal(2, rebuilt.SyntaxTrees.Length);
        Assert.Equal(2, sink.Attempts);
    }

    [Fact]
    public void RepeatedReferenceUsesOneDependencyAndTracksItsEdits()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution.AddProject("Library");
        var library = solution.Projects.Single();
        var doc = library.AddDocument("Lib.rvn", SourceText.From("class Before {}"));
        var app = ProjectId.CreateNew(solution.Id);
        solution = doc.Solution.AddProject(app, "App").AddProjectReference(app, new ProjectReference(library.Id));
        var repeated = solution.AddProjectReference(app, new ProjectReference(library.Id));
        Assert.Same(solution, repeated);
        workspace.OpenSolution(repeated);
        var first = workspace.GetCompilation(app);
        Assert.Same(workspace.GetCompilation(library.Id), Assert.Single(first.References.OfType<CompilationReference>()).Compilation);
        workspace.OpenSolution(repeated.WithDocumentText(doc.Id, SourceText.From("class After {}")));
        var next = workspace.GetCompilation(app);
        Assert.NotSame(first, next);
        Assert.Same(workspace.GetCompilation(library.Id), Assert.Single(next.References.OfType<CompilationReference>()).Compilation);
    }

    [Fact]
    public void AnalysisAndBuildHaveIndependentCachesAndRemovalEvictsBoth()
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("Test").Projects.Single();
        workspace.OpenSolution(project.Solution);
        var build = workspace.GetCompilation(project);
        var analysis = workspace.CreateAnalysisCompilation(project.Id);
        Assert.NotSame(build, analysis);
        Assert.Same(build, workspace.GetCompilation(project.Id));
        Assert.Same(analysis, workspace.CreateAnalysisCompilation(project.Id));
        workspace.OpenSolution(project.Solution.RemoveProject(project.Id));
        Assert.Throws<ArgumentException>(() => workspace.GetCompilation(project.Id));
        workspace.OpenSolution(project.Solution);
        Assert.NotSame(build, workspace.GetCompilation(project.Id));
        Assert.NotSame(analysis, workspace.CreateAnalysisCompilation(project.Id));
    }

    private sealed class RetrySink : IWorkspaceEventSink
    {
        public int Attempts { get; private set; }

        public void Report(WorkspaceEvent item)
        {
            if (item.Operation == "compilation.incrementalFallback" && ++Attempts == 1)
                throw new InvalidOperationException("Simulated interruption");
        }
    }
}

public partial class WorkspaceTest
{
    [Fact]
    public void GetCompilation_ShouldReuseUnchangedTrees()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var doc1 = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(doc1, "A.rvn", SourceText.From("a = 1"));

        var doc2 = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(doc2, "B.rvn", SourceText.From("b = 2"));

        workspace.TryApplyChanges(solution);

        var comp1 = workspace.GetCompilation(projectId);
        var treeB1 = comp1.SyntaxTrees.Single(t => t.FilePath == "B.rvn");

        var comp2 = workspace.GetCompilation(projectId);
        Assert.Same(comp1, comp2);

        // update first document only
        var doc = workspace.CurrentSolution.GetDocument(doc1)!;
        var updated = doc.WithText(SourceText.From("a = 3"));
        solution = workspace.CurrentSolution.WithDocument(updated);
        workspace.TryApplyChanges(solution);

        var comp3 = workspace.GetCompilation(projectId);
        Assert.NotSame(comp1, comp3);
        var treeB2 = comp3.SyntaxTrees.Single(t => t.FilePath == "B.rvn");
        Assert.Same(treeB1, treeB2);
    }

    [Fact]
    public async Task GetCompilation_ShouldPreserveSyntaxTreeInstanceWhenVersionMatchesAcrossSolutionSnapshots()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Main.rvn", SourceText.From("func Main() -> () { }"), "Main.rvn");
        workspace.TryApplyChanges(solution);

        var originalDocument = workspace.CurrentSolution.GetDocument(docId)!;
        var originalTree = await originalDocument.GetSyntaxTreeAsync();
        var compilation1 = workspace.GetCompilation(projectId);
        Assert.Same(originalTree, Assert.Single(compilation1.SyntaxTrees));

        solution = workspace.CurrentSolution.WithCompilationOptions(projectId, new CompilationOptions(OutputKind.ConsoleApplication));
        workspace.TryApplyChanges(solution);

        var reparsedDocument = workspace.CurrentSolution.GetDocument(docId)!;
        var reparsedTree = await reparsedDocument.GetSyntaxTreeAsync();
        Assert.Same(originalTree, reparsedTree);

        var compilation2 = workspace.GetCompilation(projectId);
        var compilationTree = Assert.Single(compilation2.SyntaxTrees);

        Assert.Same(originalTree, compilationTree);
        Assert.Same(compilation2.GetSemanticModel(reparsedTree!), compilation2.GetSemanticModel(compilationTree));
    }

    [Fact]
    public async Task GetCompilation_ConcurrentIncrementalRebuild_ProducesStableSemanticModelsAsync()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");

        var docA = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docA, "A.rvn", SourceText.From("""
class A {
    func Use(b: B) -> int {
        return b.Value()
    }
}
"""), "A.rvn");

        var docB = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docB, "B.rvn", SourceText.From("""
class B {
    func Value() -> int {
        return 1
    }
}
"""), "B.rvn");

        workspace.TryApplyChanges(solution);

        _ = workspace.GetCompilation(projectId);

        var updatedSolution = workspace.CurrentSolution.WithDocument(
            workspace.CurrentSolution.GetDocument(docA)!.WithText(SourceText.From("""
class A {
    func Use(b: B) -> int {
        return b.Value() + 1
    }
}
""")));
        workspace.TryApplyChanges(updatedSolution);

        var start = new ManualResetEventSlim(false);
        var tasks = Enumerable.Range(0, 8)
            .Select(_ => Task.Run(() =>
            {
                start.Wait();
                var compilation = workspace.GetCompilation(projectId);

                foreach (var syntaxTree in compilation.SyntaxTrees)
                {
                    var semanticModel = compilation.GetSemanticModel(syntaxTree);
                    semanticModel.GetDiagnostics().ShouldNotContain(diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
                }

                return compilation;
            }))
            .ToArray();

        start.Set();
        var compilations = await Task.WhenAll(tasks);

        compilations.Distinct(ReferenceEqualityComparer.Instance).Count().ShouldBe(1);
        compilations[0].SyntaxTrees.Length.ShouldBe(2);
    }

    [Fact]
    public void GetCompilation_ShouldIncludeMetadataReferences()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var mscorlib = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        solution = solution.AddMetadataReference(projectId, mscorlib);
        workspace.TryApplyChanges(solution);

        var compilation = workspace.GetCompilation(projectId);
        Assert.Contains(mscorlib, compilation.References);
    }

    [Fact]
    public void GetCompilation_ShouldUseReplacedMetadataReferences()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var originalReference = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        solution = solution.AddMetadataReference(projectId, originalReference);
        workspace.TryApplyChanges(solution);

        var originalCompilation = workspace.GetCompilation(projectId);
        Assert.Contains(originalReference, originalCompilation.References);

        var replacementReference = MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location);
        var project = workspace.CurrentSolution.GetProject(projectId)!;
        project = project.WithMetadataReferences([replacementReference]);
        workspace.TryApplyChanges(project.Solution);

        var updatedCompilation = workspace.GetCompilation(projectId);
        Assert.NotSame(originalCompilation, updatedCompilation);
        Assert.DoesNotContain(originalReference, updatedCompilation.References);
        Assert.Contains(replacementReference, updatedCompilation.References);
    }

    [Fact]
    public void GetCompilation_ShouldIncludeProjectReferences()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var libId = ProjectId.CreateNew(solution.Id);
        var appId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(libId, "Lib");
        solution = solution.AddProject(appId, "App");
        solution = solution.AddProjectReference(appId, new ProjectReference(libId));
        workspace.TryApplyChanges(solution);

        var libComp = workspace.GetCompilation(libId);
        var appComp = workspace.GetCompilation(appId);

        var refComp = Assert.Single(appComp.References.OfType<CompilationReference>());
        Assert.Same(libComp, refComp.Compilation);
    }

    [Fact]
    public void GetCompilation_CircularProjectReference_ShouldThrow()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var aId = ProjectId.CreateNew(solution.Id);
        var bId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(aId, "A");
        solution = solution.AddProject(bId, "B");
        solution = solution.AddProjectReference(aId, new ProjectReference(bId));
        solution = solution.AddProjectReference(bId, new ProjectReference(aId));
        workspace.TryApplyChanges(solution);

        Assert.Throws<InvalidOperationException>(() => workspace.GetCompilation(aId));
    }
}
