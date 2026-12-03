using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "DotNet")]
public sealed class CompilerDiagnosticReuseTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AnalysisAndEmit_PreserveGeneratedBodiesAndAnalyzerDiagnostics(bool reuseCompilation)
    {
        var instrumentation = new PerformanceInstrumentation();
        var generator = new CountingGenerator();
        var analyzer = new ObservingAnalyzer();
        var (workspace, project) = CreateProject(generator, analyzer, instrumentation);
        var compilation = workspace.GetCompilation(project.Id);
        Assert.Equal(1, generator.Executions);

        var diagnostics = reuseCompilation
            ? workspace.GetDiagnostics(project, compilation)
            : workspace.GetDiagnostics(project.Id);

        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var generatedDiagnostic = Assert.Single(diagnostics.Where(diagnostic => diagnostic.Id == "AN9020"));
        Assert.EndsWith("Generated.rvn", generatedDiagnostic.Location.SourceTree!.FilePath);
        Assert.Equal(2, analyzer.Trees.Count);
        Assert.All(analyzer.Compilations, seen => Assert.Equal(reuseCompilation, ReferenceEquals(compilation, seen)));
        Assert.Equal(reuseCompilation ? 1 : 2, generator.Executions);

        var passesBeforeEmit = instrumentation.DiagnosticBinding.CaptureSnapshot().FullPasses;
        using var image = new MemoryStream();
        var result = compilation.Emit(image, null, diagnostics);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        Assert.Contains(result.Diagnostics, diagnostic => diagnostic.Id == "AN9020");
        Assert.Equal(reuseCompilation ? 0 : compilation.SyntaxTrees.Length,
            instrumentation.DiagnosticBinding.CaptureSnapshot().FullPasses - passesBeforeEmit);
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal(42, assembly.GetType("Consumer", throwOnError: true)!
            .GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!.Invoke(null, null));

        var calls = analyzer.Trees.Count;
        var repeated = reuseCompilation
            ? workspace.GetDiagnostics(project, compilation)
            : workspace.GetDiagnostics(project.Id);
        Assert.Equal(diagnostics, repeated);
        Assert.Equal(calls, analyzer.Trees.Count);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SuppliedCompilationDiagnostics_PreserveCompilerAndGeneratorFailures(bool generatorFailure)
    {
        var generator = new CountingGenerator { Fail = generatorFailure };
        var (workspace, project) = CreateProject(generator, new ObservingAnalyzer(), new PerformanceInstrumentation(),
            "class Consumer { static func Run() -> int => MissingValue }");
        var compilation = workspace.GetCompilation(project.Id);
        var diagnostics = workspace.GetDiagnostics(project, compilation);
        Assert.Contains(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        Assert.Equal(generatorFailure, diagnostics.Any(diagnostic => diagnostic.Id == "RVNGEN001"));
        using var image = new MemoryStream();
        Assert.False(compilation.Emit(image, null, diagnostics).Success);
        Assert.Equal(0, image.Length);
        Assert.Equal(1, generator.Executions);
    }

    private static (AdhocWorkspace Workspace, Project Project) CreateProject(
        CountingGenerator generator, ObservingAnalyzer analyzer, PerformanceInstrumentation instrumentation,
        string source = "class Consumer { static func Run() -> int => Generated.Value() }")
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution.AddProject("DiagnosticReuse" + Guid.NewGuid().ToString("N"));
        var projectId = solution.Projects.Single().Id;
        solution = solution.WithCompilationOptions(projectId,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, performanceInstrumentation: instrumentation))
            .AddDocument(DocumentId.CreateNew(projectId), "Consumer.rvn", SourceText.From(source))
            .AddGeneratorReference(projectId, new GeneratorReference(generator))
            .AddAnalyzerReference(projectId, new AnalyzerReference(analyzer));
        foreach (var reference in TestMetadataReferences.Default)
            solution = solution.AddMetadataReference(projectId, reference);
        Assert.True(workspace.TryApplyChanges(solution));
        return (workspace, workspace.CurrentSolution.GetProject(projectId)!);
    }

    private sealed class CountingGenerator : ISourceGenerator
    {
        public int Executions { get; private set; }
        public bool Fail { get; init; }

        public void Initialize(GeneratorInitializationContext context) { }

        public void Execute(GeneratorExecutionContext context)
        {
            Executions++;
            if (Fail)
                throw new InvalidOperationException("Generator failure for regression coverage.");
            context.AddSource("Generated", "class Generated { static func Value() -> int => 42 }");
        }
    }

    private sealed class ObservingAnalyzer : DiagnosticAnalyzer
    {
        private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
            "AN9020", "Generated tree", null, string.Empty, "Generated tree observed", "Tests", DiagnosticSeverity.Info);

        public List<SyntaxTree> Trees { get; } = [];
        public List<Compilation> Compilations { get; } = [];
        public override ImmutableArray<DiagnosticDescriptor> SupportedDiagnostics => [Descriptor];

        public override void Initialize(AnalysisContext context)
        {
            context.RegisterSyntaxTreeAction(context =>
            {
                Trees.Add(context.SyntaxTree);
                Compilations.Add(context.Compilation);
                if (context.SyntaxTree.FilePath.EndsWith("Generated.rvn", StringComparison.Ordinal))
                    context.ReportDiagnostic(Diagnostic.Create(Descriptor, context.SyntaxTree.GetRoot().GetLocation()));
            });
        }
    }
}
