using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

public partial class DocumentTests
{
    [Fact]
    public async Task GetSyntaxTreeAsync_ShouldReturnSameInstance()
    {
        var source = SourceText.From("x = 1");
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Test.rvn", source);
        var document = solution.GetDocument(documentId)!;

        var tree1 = await document.GetSyntaxTreeAsync();
        var tree2 = await document.GetSyntaxTreeAsync();
        Assert.NotNull(tree1);
        Assert.Same(tree1, tree2);
    }

    [Fact]
    public void NonRavenDocument_ShouldNotHaveSyntaxTree()
    {
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Readme.txt", SourceText.From("Hello"));

        var doc = solution.GetDocument(docId)!;
        var tree = doc.GetSyntaxTreeAsync().Result;
        Assert.Null(tree);
    }

    [Fact]
    public void SupportsSyntaxTree_ShouldReflectFileExtension()
    {
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId1 = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId1, "Test.rvn", SourceText.From("x = 1"));
        var docId2 = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId2, "Readme.txt", SourceText.From("Hello"));

        var doc1 = solution.GetDocument(docId1)!;
        var doc2 = solution.GetDocument(docId2)!;

        Assert.True(doc1.SupportsSyntaxTree);
        Assert.False(doc2.SupportsSyntaxTree);
        Assert.True(doc1.SupportsSemanticModel);
        Assert.False(doc2.SupportsSemanticModel);
    }

    [Fact]
    public async Task WithSyntaxRoot_ShouldUpdateTreeAndText()
    {
        var source = SourceText.From("x = 1");
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Test.rvn", source);
        var document = solution.GetDocument(docId)!;

        var newTree = SyntaxFactory.ParseSyntaxTree("x = 2");
        var newDoc = document.WithSyntaxRoot(newTree.GetRoot());

        var updatedText = await newDoc.GetTextAsync();
        Assert.Equal("x = 2", updatedText.ToString());
        var tree = await newDoc.GetSyntaxTreeAsync();
        Assert.Same(newTree, tree);
    }

    [Fact]
    public async Task GetTextChangesAsync_ShouldReturnChanges()
    {
        var source = SourceText.From("x = 1");
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Test.rvn", source);
        var document = solution.GetDocument(docId)!;

        var newDoc = document.WithText(SourceText.From("x = 2"));

        var changes = await newDoc.GetTextChangesAsync(document);
        Assert.Single(changes);
    }

    [Fact]
    public async Task WithText_ShouldSeedIncrementalSyntaxTreeWhenOriginalTreeWasCached()
    {
        var source = SourceText.From(
            """
            let x = 1
            let y = 2
            """);
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Test.rvn", source);
        var document = solution.GetDocument(docId)!;

        var originalTree = await document.GetSyntaxTreeAsync();
        Assert.NotNull(originalTree);

        var updatedText = SourceText.From(
            """
            let x = 3
            let y = 2
            """);
        var updatedDocument = document.WithText(updatedText);

        var cachedTree = GetCachedSyntaxTree(updatedDocument);
        Assert.NotNull(cachedTree);
        Assert.Equal(updatedText.ToString(), cachedTree!.GetText().ToString());

        var updatedTree = await updatedDocument.GetSyntaxTreeAsync();
        Assert.Same(cachedTree, updatedTree);
    }

    [Fact]
    public async Task GetTextVersionAsync_ShouldReturnVersion()
    {
        var source = SourceText.From("x = 1");
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Test.rvn", source);
        var document = solution.GetDocument(docId)!;

        var version = await document.GetTextVersionAsync();
        Assert.Equal(document.Version, version);
    }

    private static SyntaxTree? GetCachedSyntaxTree(Document document)
    {
        var documentInfoField = typeof(Document).GetField("_info", BindingFlags.Instance | BindingFlags.NonPublic);
        var documentInfo = documentInfoField?.GetValue(document);
        Assert.NotNull(documentInfo);

        var syntaxTreeField = documentInfo!.GetType().GetField("_syntaxTree", BindingFlags.Instance | BindingFlags.NonPublic);
        return syntaxTreeField?.GetValue(documentInfo) as SyntaxTree;
    }
}

public partial class WorkspaceTest
{
    [Fact]
    public void AddProjectAndDocument_ShouldPreserveIds()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "MyProject");
        workspace.TryApplyChanges(solution);

        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Test.rvn", SourceText.From("class Test {}"));
        workspace.TryApplyChanges(solution);

        var retrieved = workspace.CurrentSolution.GetDocument(docId);
        Assert.Equal("Test.rvn", retrieved?.Name);
        Assert.Equal(docId, retrieved?.Id);
    }

    [Fact]
    public async Task UpdateDocumentText_ShouldCreateNewVersion()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;

        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "Project");
        workspace.TryApplyChanges(solution);

        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Main.rvn", SourceText.From("print(1);"));
        workspace.TryApplyChanges(solution);

        var originalDoc = workspace.CurrentSolution.GetDocument(docId)!;
        var originalVersion = originalDoc.Version;
        var originalProjectVersion = workspace.CurrentSolution.GetProject(projectId)!.Version;
        var originalSolutionVersion = workspace.CurrentSolution.Version;

        var updatedText = SourceText.From("print(2);");
        var updatedDoc = originalDoc.WithText(updatedText);
        solution = solution.WithDocument(updatedDoc);
        workspace.TryApplyChanges(solution);

        var finalDoc = workspace.CurrentSolution.GetDocument(docId)!;
        Assert.Equal(docId, finalDoc.Id);
        Assert.NotEqual(originalVersion, finalDoc.Version);
        Assert.NotEqual(originalProjectVersion, workspace.CurrentSolution.GetProject(projectId)!.Version);
        Assert.NotEqual(originalSolutionVersion, workspace.CurrentSolution.Version);
        Assert.Equal(updatedText.ToString(), (await finalDoc.GetTextAsync()).ToString());
    }

    [Fact]
    public void WorkspaceEvents_ShouldRaiseOnDocumentChange()
    {
        var triggered = false;
        var workspace = new AdhocWorkspace();
        workspace.WorkspaceChanged += (_, args) =>
        {
            if (args.Kind == WorkspaceChangeKind.DocumentChanged)
                triggered = true;
        };

        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        workspace.TryApplyChanges(solution);

        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Code.rvn", SourceText.From("x = 1"));
        workspace.TryApplyChanges(solution);

        var doc = workspace.CurrentSolution.GetDocument(docId)!;
        var updated = doc.WithText(SourceText.From("x = 2"));
        var newSolution = solution.WithDocument(updated);
        workspace.TryApplyChanges(newSolution);

        Assert.True(triggered);
    }

    [Fact]
    public void WorkspaceEvents_ShouldRaiseOnProjectAdded()
    {
        WorkspaceChangeEventArgs? args = null;
        var workspace = new AdhocWorkspace();
        workspace.WorkspaceChanged += (_, e) => args = e;

        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        var newSolution = solution.AddProject(projectId, "P");
        workspace.TryApplyChanges(newSolution);

        Assert.NotNull(args);
        Assert.Equal(WorkspaceChangeKind.ProjectAdded, args!.Kind);
        Assert.Equal(projectId, args.ProjectId);
        Assert.Null(args.DocumentId);
    }

    [Fact]
    public void WorkspaceEvents_ShouldRaiseOnDocumentAdded()
    {
        WorkspaceChangeEventArgs? args = null;
        var workspace = new AdhocWorkspace();
        workspace.WorkspaceChanged += (_, e) => args = e;

        var solution = workspace.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        workspace.TryApplyChanges(solution);

        var docId = DocumentId.CreateNew(projectId);
        var newSolution = solution.AddDocument(docId, "Code.rvn", SourceText.From("x = 1"));
        workspace.TryApplyChanges(newSolution);

        Assert.NotNull(args);
        Assert.Equal(WorkspaceChangeKind.DocumentAdded, args!.Kind);
        Assert.Equal(projectId, args.ProjectId);
        Assert.Equal(docId, args.DocumentId);
    }

    [Fact]
    public void TryApplyChanges_SameSolution_ShouldNotRaiseEvents()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var triggered = false;
        workspace.WorkspaceChanged += (_, __) => triggered = true;

        workspace.TryApplyChanges(solution);

        Assert.False(triggered);
    }
}

[Trait("Target", "Shared")]
public sealed class WorkspaceSnapshotTests
{
    [Fact]
    public void ConcurrentReadersShareOneFacadePerSnapshot()
    {
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        var id = DocumentId.CreateNew(projectId);
        solution = solution.AddProject(projectId, "App").AddDocument(id, "App.rvn", SourceText.From("1"));
        var documents = new Document[128];
        Parallel.For(0, documents.Length, i => documents[i] = solution.GetDocument(id)!);
        var project = solution.GetProject(projectId)!;
        var document = project.GetDocument(id)!;
        Assert.All(documents, item => Assert.Same(document, item));
        Assert.Same(project, document.Project);
        var next = solution.WithTargetFramework(projectId, "net11.0");
        Assert.Same(next, next.GetDocument(id)!.Solution);
        Assert.NotSame(document, next.GetDocument(id));
        Assert.True(VersionUtilities.HasProjectChanged(solution, next, projectId));
        Assert.False(VersionUtilities.HasDocumentChanged(solution, next, id));
    }

    [Fact]
    public void RemovingDocumentReportsBothSnapshotsAndStableIds()
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("App").Projects.Single();
        var document = project.AddDocument("App.rvn", SourceText.From("1"));
        workspace.OpenSolution(document.Solution);
        WorkspaceChangeEventArgs? change = null;
        workspace.WorkspaceChanged += (_, e) => change = e;
        var next = document.Solution.RemoveDocument(document.Id);
        Assert.True(workspace.TryApplyChanges(next));
        Assert.Equal(WorkspaceChangeKind.DocumentRemoved, change!.Kind);
        Assert.Equal(document.Id, change.DocumentId);
        Assert.Equal(project.Id, change.ProjectId);
        Assert.Same(document.Solution, change.OldSolution);
        Assert.Same(next, change.NewSolution);
        Assert.Null(next.GetDocument(document.Id));
        Assert.Same(next, next.RemoveDocument(document.Id));
    }

    [Fact]
    public void RejectsForeignWorkspaceAndServices()
    {
        var workspace = new AdhocWorkspace();
        var original = workspace.CurrentSolution;
        Assert.Throws<InvalidOperationException>(() => workspace.OpenSolution(new AdhocWorkspace().CurrentSolution));
        Assert.Throws<InvalidOperationException>(() => workspace.TryApplyChanges(new Solution(new HostServices(new SyntaxTreeProvider()))));
        Assert.Same(original, workspace.CurrentSolution);
    }

    [Fact]
    public void ReferenceAndOptionChangesStayInNewSolution()
    {
        var original = new Solution(HostServices.Default).AddProject("App");
        var app = original.Projects.Single();
        var dependency = ProjectId.CreateNew(original.Id);
        var reference = new ProjectReference(dependency);
        Assert.Throws<InvalidOperationException>(() => original.AddProjectReference(app.Id, reference));
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var next = original.AddProject(dependency, "Lib").AddProjectReference(app.Id, reference)
            .WithCompilationOptions(app.Id, options).WithCompilerGeneratedFilesOutputPath(app.Id, "generated");
        var changed = next.GetProject(app.Id)!;
        Assert.Equal(reference, Assert.Single(changed.ProjectReferences));
        Assert.Same(options, changed.CompilationOptions);
        Assert.Equal("generated", changed.CompilerGeneratedFilesOutputPath);
        Assert.Empty(app.ProjectReferences);
        Assert.Null(app.CompilationOptions);
        Assert.Null(app.CompilerGeneratedFilesOutputPath);
        Assert.Same(next, next.AddProject(app.Id, "Ignored"));
        Assert.Null(next.RemoveProject(dependency).GetProject(dependency));
    }
}
