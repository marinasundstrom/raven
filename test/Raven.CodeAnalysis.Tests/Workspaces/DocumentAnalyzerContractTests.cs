using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class DocumentAnalyzerContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    private static AnalyzerDiagnosticsResult Run(DiagnosticAnalyzer[] analyzers, IWorkspaceEventSink? sink = null,
        CancellationToken token = default, bool concurrent = true, bool busySkip = false)
    {
        var tree = SyntaxTree.ParseText("class C { func M() { 1 + 2 } }\nclass D {}", path: "/tmp/input.rvn");
        var compilation = Compilation.Create("Failures", [tree], References, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var project = new ProjectInfo(new ProjectInfo.ProjectAttributes(ProjectId.CreateNew(SolutionId.CreateNew()), "Failures", VersionStamp.Create()),
            [], analyzerReferences: analyzers.Select(a => new AnalyzerReference(a)));
        return DocumentAnalyzerDriver.RunWithResult(project, tree, compilation,
            new CompilationWithAnalyzersOptions(concurrentAnalysis: concurrent), sink, token,
            allowBusySkip: busySkip, includeCompilationActions: true);
    }

    [Theory]
    [InlineData("Initialize")]
    [InlineData("Compilation")]
    [InlineData("SyntaxTree")]
    [InlineData("Symbol")]
    [InlineData("SyntaxNode")]
    [InlineData("Operation")]
    public void FailingPhaseKeepsIndependentDiagnostics(string phase)
    {
        var sink = new CollectingSink();
        var result = Run([new FailingAnalyzer(phase), new HealthyAnalyzer()], sink);
        Assert.False(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("AN9000", diagnostic.Id);
        Assert.Equal(typeof(HealthyAnalyzer).FullName, diagnostic.Properties["Raven.AnalyzerName"]);
        var failure = Assert.Single(sink.Events, e => e.Operation == "documentAnalyzer.failure");
        Assert.Contains("phase=" + phase, failure.Detail);
        Assert.Contains("outcome=completedWithFailures", sink.Events.Last().Detail);
        if (phase == "SyntaxNode")
            Assert.Contains("failures=2", sink.Events.Last().Detail);
    }

    [Fact]
    public void EmptyPlanHonorsCancellation()
    {
        var sink = new CollectingSink();
        var token = new CancellationToken(true);
        var error = Assert.Throws<OperationCanceledException>(() => Run([], sink, token));
        Assert.Equal(token, error.CancellationToken);
        Assert.Contains("outcome=canceled", Assert.Single(sink.Events).Detail);
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(true, true)]
    public void DuplicateReportsAreMergedWithoutSink(bool concurrent, bool busySkip)
    {
        var result = Run([new HealthyAnalyzer(), new HealthyAnalyzer()], concurrent: concurrent, busySkip: busySkip);
        Assert.True(result.Succeeded);
        Assert.Equal("AN9000", Assert.Single(result.Diagnostics).Id);
    }

    [Fact]
    public void DisablingConcurrencyPreservesRegistrationOrder()
    {
        var order = new List<int>();
        var result = Run([new OrderedAnalyzer(order, 1, true), new OrderedAnalyzer(order, 2, false)], concurrent: false);
        Assert.True(result.Succeeded);
        Assert.Equal(new[] { 1, 2 }, order);
    }

    private sealed class OrderedAnalyzer(List<int> order, int index, bool concurrent) : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context)
        {
            if (concurrent)
                context.EnableConcurrentExecution();
            context.RegisterSyntaxTreeAction(_ => order.Add(index));
        }
    }

    [Fact]
    public void DisabledAnalyzerIsSkippedBeforeInitialization()
    {
        var sink = new CollectingSink();
        var result = Run([new OptOutAnalyzer()], sink);
        Assert.True(result.Succeeded);
        Assert.Empty(result.Diagnostics);
        Assert.Contains("analyzers=0,", sink.Events.First().Detail);
    }

    private sealed class OptOutAnalyzer : DiagnosticAnalyzer, ICompilationOptionsAwareAnalyzer
    {
        public bool ShouldAnalyze(CompilationOptions options) => false;

        public override void Initialize(AnalysisContext context) => throw new InvalidOperationException();
    }

    private sealed class CollectingSink : IWorkspaceEventSink
    {
        public List<WorkspaceEvent> Events { get; } = [];
        public void Report(WorkspaceEvent item) => Events.Add(item);
    }

    private sealed class HealthyAnalyzer : DiagnosticAnalyzer
    {
        private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create("AN9000", "Healthy", null, "", "Healthy analyzer ran", "Testing", DiagnosticSeverity.Warning);

        public override void Initialize(AnalysisContext context)
        {
            context.EnableConcurrentExecution();
            context.RegisterSyntaxTreeAction(action => action.ReportDiagnostic(Diagnostic.Create(Rule, Location.None)));
        }
    }

    private sealed class FailingAnalyzer(string phase) : DiagnosticAnalyzer
    {
        private static void Fail() => throw new InvalidOperationException("Broken analyzer callback");
        public override void Initialize(AnalysisContext context)
        {
            switch (phase)
            {
                case "Initialize": Fail(); break;
                case "Compilation": context.RegisterCompilationAction(_ => Fail()); break;
                case "SyntaxTree": context.RegisterSyntaxTreeAction(_ => Fail()); break;
                case "Symbol": context.RegisterSymbolAction(_ => Fail(), SymbolKind.Type); break;
                case "SyntaxNode": context.RegisterSyntaxNodeAction(_ => Fail(), SyntaxKind.ClassDeclaration); break;
                case "Operation": context.RegisterOperationAction(_ => Fail(), OperationKind.ExpressionStatement); break;
            }
        }
    }
}
