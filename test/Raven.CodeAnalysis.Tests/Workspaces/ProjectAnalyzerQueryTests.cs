using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class ProjectAnalyzerQueryTests
{
    private static (AdhocWorkspace Workspace, Document Document, Probe Analyzer) Create()
    {
        var workspace = new AdhocWorkspace();
        var analyzer = new Probe();
        var project = workspace.CurrentSolution.AddProject("App").Projects.Single()
            .AddAnalyzerReference(new AnalyzerReference(analyzer));
        var doc = project.AddDocument("a.rvn", SourceText.From("class C {}"));
        workspace.OpenSolution(doc.Solution);
        return (workspace, doc, analyzer);
    }

    [Theory]
    [InlineData("public")]
    [InlineData("emitting")]
    [InlineData("project")]
    [InlineData("snapshot")]
    public void CancellationPrecedesCacheHits(string scope)
    {
        var (workspace, doc, analyzer) = Create();
        var id = doc.Project.Id;
        var compilation = workspace.GetCompilation(id);
        void Query(CancellationToken token)
        {
            _ = scope switch
            {
                "public" => workspace.GetDiagnostics(id, cancellationToken: token),
                "emitting" => workspace.GetDiagnostics(doc.Project, compilation, cancellationToken: token),
                "project" => workspace.GetProjectAnalyzerDiagnostics(id, cancellationToken: token),
                _ => workspace.GetProjectAnalyzerDiagnostics(id, compilation, cancellationToken: token)
            };
        }

        Query(default);
        var token = new CancellationToken(true);
        var error = Assert.Throws<OperationCanceledException>(() => Query(token));
        Assert.Equal(token, error.CancellationToken);
        Assert.Equal(1, analyzer.CompilationCalls);
    }

    [Fact]
    public void ProjectReusesTreeResultsAndSkipsNonSourceDocuments()
    {
        var (workspace, doc, analyzer) = Create();
        var second = doc.Project.AddDocument("b.rvn", SourceText.From("class B {}"));
        workspace.OpenSolution(second.Project.AddDocument("notes.txt", SourceText.From("notes")).Solution);
        workspace.GetDocumentAnalyzerDiagnostics(doc.Project.Id, doc.Id);
        Assert.Equal(1, analyzer.TreeCalls);
        var results = workspace.GetProjectAnalyzerDiagnostics(doc.Project.Id);
        var reported = Assert.Single(results.Where(d => d.Id == "AN9130"));
        Assert.Equal(typeof(Probe).FullName, reported.Properties[AnalyzerDiagnosticProperties.AnalyzerName]);
        Assert.Equal(results.ToArray(), workspace.GetProjectAnalyzerDiagnostics(doc.Project.Id).ToArray());
        Assert.Equal(2, analyzer.TreeCalls);
        Assert.Equal(1, analyzer.CompilationCalls);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IncompleteProjectResultsAreRetried(bool coordinated)
    {
        var (workspace, doc, analyzer) = Create();
        analyzer.FailOnce = true;
        Diagnostic[] Query() => (coordinated
            ? workspace.GetProjectAnalyzerDiagnostics(doc.Project.Id)
            : workspace.GetDiagnostics(doc.Project.Id)).Where(d => d.Id == "AN9130").ToArray();

        Assert.Empty(Query());
        Assert.Single(Query());
        Assert.Single(Query());
        Assert.Equal(2, analyzer.CompilationCalls);
        Assert.Equal(coordinated ? 1 : 2, analyzer.TreeCalls);
    }

    [Fact]
    public async Task BusyProjectSkipsCallbacksAndRetriesAfterRelease()
    {
        var (workspace, doc, analyzer) = Create();
        workspace.OpenSolution(doc.Project.AddDocument("b.rvn", SourceText.From("class B {}")).Solution);
        var compilation = workspace.GetCompilation(doc.Project.Id);
        var models = compilation.SyntaxTrees.Select(tree => compilation.GetSemanticModel(tree)).ToArray();
        using var timeout = new CancellationTokenSource(TimeSpan.FromSeconds(10));
        AnalyzerDiagnosticsResult Query() => workspace.GetProjectAnalyzerResult(doc.Project.Id, compilation,
            cancellationToken: timeout.Token, allowBusySkip: true);

        using (await models[1].EnterSemanticAccessAsync(timeout.Token))
        {
            Assert.False(Query().Succeeded);
            Assert.Equal(0, analyzer.CompilationCalls);
        }

        Assert.True(Query().Succeeded);
        Assert.Equal(1, analyzer.CompilationCalls);
        Assert.Equal(2, analyzer.TreeCalls);
    }

    private sealed class Probe : DiagnosticAnalyzer
    {
        private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create(
            "AN9130", "Project", null, "", "Project", "Testing", DiagnosticSeverity.Warning);
        public bool FailOnce { get; set; }
        public int TreeCalls { get; private set; }
        public int CompilationCalls { get; private set; }

        public override void Initialize(AnalysisContext context)
        {
            context.RegisterSyntaxTreeAction(_ => TreeCalls++);
            context.RegisterCompilationAction(action =>
            {
                CompilationCalls++;
                if (FailOnce && CompilationCalls == 1)
                    throw new InvalidOperationException("Retry");
                action.ReportDiagnostic(Diagnostic.Create(Rule, Location.None));
            });
        }
    }
}
