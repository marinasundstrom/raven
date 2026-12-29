using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class DocumentAnalyzerQueryTests
{
    private static (AdhocWorkspace Workspace, Document Doc) Create(string source, Probe analyzer,
        CompilationOptions? options = null, bool includeFailure = false)
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("App", compilationOptions: options).Projects.Single();
        var solution = project.Solution;
        if (includeFailure)
            solution = solution.AddAnalyzerReference(project.Id, new AnalyzerReference(new Broken()));
        solution = solution.AddAnalyzerReference(project.Id, new AnalyzerReference(analyzer));
        var doc = solution.GetProject(project.Id)!.AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        return (workspace, doc);
    }

    [Theory]
    [InlineData("class C {}", 1)]
    [InlineData("[LocalMacro]\nclass Support {}", 1)]
    [InlineData("[LocalMacro]\nclass Support {}\nfunc Main() -> int => 0", 2)]
    public void VisitsEachOwnedProjectionAndRunsCompilationActionsOnce(string source, int count)
    {
        var analyzer = new Probe();
        var (workspace, doc) = Create(source, analyzer);
        var diagnostics = workspace.GetDocumentDiagnosticsWithAnalyzers(doc.Project.Id, doc.Id);
        var compilation = workspace.CreateAnalysisCompilation(doc.Project.Id);
        var trees = compilation.GetDocumentSemanticTrees(doc.SyntaxTree!);
        Assert.Equal(count, trees.Length);
        Assert.Equal(trees.ToArray(), analyzer.Trees);
        Assert.Equal(1, analyzer.CompilationCalls);
        var reported = diagnostics.Where(d => d.Id == "AN9100").ToArray();
        Assert.Equal(count, reported.Length);
        Assert.All(reported, d =>
        {
            Assert.Contains(d.Location.SourceTree, trees);
            Assert.Equal(typeof(Probe).FullName, d.Properties[AnalyzerDiagnosticProperties.AnalyzerName]);
        });
    }

    [Fact]
    public void AnalyzerFailureKeepsCompilerDiagnosticsAndOtherAnalyzers()
    {
        var (workspace, doc) = Create("class C { public func M() -> {} }", new Probe(), includeFailure: true);
        var expected = workspace.GetDocumentDiagnostics(doc.Project.Id, doc.Id);
        Assert.NotEmpty(expected);
        var diagnostics = workspace.GetDocumentDiagnosticsWithAnalyzers(doc.Project.Id, doc.Id);
        Assert.All(expected, d => Assert.Contains(d, diagnostics));
        Assert.Single(diagnostics.Where(d => d.Id == "AN9100"));
    }

    [Fact]
    public void DisabledAnalysisSkipsCallbacks()
    {
        var analyzer = new Probe();
        var (workspace, doc) = Create("class C {}", analyzer, new CompilationOptions().WithRunAnalyzers(false));
        Assert.Equal(workspace.GetDocumentDiagnostics(doc.Project.Id, doc.Id).ToArray(),
            workspace.GetDocumentDiagnosticsWithAnalyzers(doc.Project.Id, doc.Id).ToArray());
        Assert.Empty(analyzer.Trees);
        Assert.Equal(0, analyzer.CompilationCalls);
    }

    [Fact]
    public void SuppressionIsAppliedAfterAnalysis()
    {
        var options = new CompilationOptions().WithSpecificDiagnosticOption("AN9100", ReportDiagnostic.Suppress);
        var (workspace, doc) = Create("class C {}", new Probe(), options);
        var normal = workspace.GetDocumentDiagnosticsWithAnalyzers(doc.Project.Id, doc.Id);
        Assert.DoesNotContain(normal, d => d.Id == "AN9100");
        var all = workspace.GetDocumentDiagnosticsWithAnalyzers(doc.Project.Id, doc.Id,
            new CompilationWithAnalyzersOptions(reportSuppressedDiagnostics: true));
        Assert.True(Assert.Single(all.Where(d => d.Id == "AN9100")).IsSuppressed);
    }

    private sealed class Probe : DiagnosticAnalyzer
    {
        private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create(
            "AN9100", "Tree", null, "", "Tree", "Testing", DiagnosticSeverity.Warning);
        public List<SyntaxTree> Trees { get; } = [];
        public int CompilationCalls { get; private set; }

        public override void Initialize(AnalysisContext context)
        {
            context.RegisterCompilationAction(_ => CompilationCalls++);
            context.RegisterSyntaxTreeAction(action =>
            {
                Trees.Add(action.SyntaxTree);
                var diagnostic = Diagnostic.Create(Rule, Location.Create(action.SyntaxTree, new TextSpan(0, 1)));
                action.ReportDiagnostic(diagnostic);
                action.ReportDiagnostic(diagnostic);
            });
        }
    }

    private sealed class Broken : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context)
            => context.RegisterSyntaxTreeAction(_ => throw new InvalidOperationException("test failure"));
    }
}
