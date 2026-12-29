using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class DocumentSemanticContractTests
{
    [Fact]
    public async Task DetachedProjectKeepsItsOptionsAssemblyAndReferences()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var library = new Solution(HostServices.Default).AddProject("Library").Projects.Single();
        var project = library.Solution.AddProject("App", assemblyName: "Output", compilationOptions: options)
            .Projects.Single(p => p.Name == "App");
        var solution = project.Solution.AddProjectReference(project.Id, new ProjectReference(library.Id));
        var doc = solution.GetProject(project.Id)!.AddDocument("a.rvn", SourceText.From("class C {}"));
        var model = await doc.GetSemanticModelAsync();
        Assert.NotNull(model);
        Assert.Same(doc.SyntaxTree, model!.SyntaxTree);
        Assert.Equal("Output", model.Compilation.AssemblyName);
        Assert.Equal(options.OutputKind, model.Compilation.Options.OutputKind);
        Assert.Equal("Library", Assert.Single(model.Compilation.References.OfType<CompilationReference>()).Compilation.AssemblyName);
    }

    [Fact]
    public async Task StaleDocumentUsesOneCurrentSnapshotForAllQueries()
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From("class Before {}"));
        workspace.OpenSolution(doc.Solution);
        var initial = await doc.GetSemanticModelAsync();
        workspace.OpenSolution(doc.WithText(SourceText.From("class After {}")).Solution);
        var current = workspace.CurrentSolution.GetDocument(doc.Id)!;
        var model = await doc.GetSemanticModelAsync();
        Assert.NotNull(model);
        Assert.NotSame(initial, model);
        Assert.Same(current.SyntaxTree, model!.SyntaxTree);
        Assert.Same(model, await doc.GetSemanticModelAsync(0));
        Assert.Same(model, await current.GetSemanticModelAsync(current.Text.Length));
        Assert.Contains("After", (await doc.GetExpandedSyntaxRootAsync())!.ToString());
    }

    [Fact]
    public async Task RemovedDocumentCannotAcquireAnotherDocumentsTree()
    {
        var workspace = new AdhocWorkspace();
        var source = SourceText.From("class C {}");
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single().AddDocument("a.rvn", source);
        workspace.OpenSolution(doc.Solution);
        var replacement = doc.Solution.RemoveDocument(doc.Id).GetProject(doc.Project.Id)!.AddDocument("b.rvn", source);
        workspace.OpenSolution(replacement.Solution);
        Assert.Null(await doc.GetSemanticModelAsync());
        Assert.Null(await doc.GetSemanticModelAsync(0));
        Assert.Null(await doc.GetExpandedSyntaxRootAsync());
    }

    [Fact]
    public async Task MixedDocumentSelectsMacroByPositionAndConsumerByDefault()
    {
        var workspace = new AdhocWorkspace();
        const string source = "[LocalMacro]\nclass Support { val Value: int => 42 }\nfunc Main() -> int => 0";
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single().AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        var compilation = workspace.GetCompilation(doc.Project.Id);
        var macro = await doc.GetSemanticModelAsync(source.IndexOf("Support", StringComparison.Ordinal));
        var consumer = await doc.GetSemanticModelAsync(source.IndexOf("Main", StringComparison.Ordinal));
        Assert.Contains(macro!.SyntaxTree, compilation.MacroSyntaxTrees);
        Assert.Contains(consumer!.SyntaxTree, compilation.SyntaxTrees);
        Assert.Same(consumer, await doc.GetSemanticModelAsync());
    }

    [Fact]
    public async Task UnsupportedDocumentHasNoSemanticView()
    {
        var doc = new Solution(HostServices.Default).AddProject("App").Projects.Single()
            .AddDocument("a.txt", SourceText.From("a"));
        Assert.Null(await doc.GetSemanticModelAsync());
        Assert.Null(await doc.GetSemanticModelAsync(1));
        Assert.Null(await doc.GetExpandedSyntaxRootAsync());
        await Assert.ThrowsAsync<ArgumentOutOfRangeException>(() => doc.GetSemanticModelAsync(-1));
        await Assert.ThrowsAsync<ArgumentOutOfRangeException>(() => doc.GetSemanticModelAsync(2));
    }

    [Fact]
    public async Task CanceledQueriesStopBeforeCompiling()
    {
        var doc = new Solution(HostServices.Default).AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From("class C {}"));
        var canceled = new CancellationToken(true);
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => doc.GetSemanticModelAsync(canceled));
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => doc.GetSemanticModelAsync(0, canceled));
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => doc.GetExpandedSyntaxRootAsync(canceled));
    }
}
