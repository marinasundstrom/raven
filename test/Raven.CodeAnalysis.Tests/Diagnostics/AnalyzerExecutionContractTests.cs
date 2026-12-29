using System.Collections.Immutable;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class AnalyzerExecutionContractTests
{
    private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create(
        "TEST002", "Title", null, "", "Reported {0}", "Tests", DiagnosticSeverity.Warning);

    private sealed class Analyzer(Action<AnalysisContext> initialize) : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context) => initialize(context);
    }

    private static Compilation CreateCompilation(params SyntaxTree[] trees) =>
        Compilation.Create("AnalyzerExecution", trees, [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    [Fact]
    public void ConcurrentReadersObserveOneCompleteRegistration()
    {
        var attempts = 0;
        var analyzer = new Analyzer(context =>
        {
            Interlocked.Increment(ref attempts);
            context.RegisterSyntaxTreeAction(_ => { });
            context.EnableConcurrentExecution();
            context.RegisterSymbolAction(_ => { }, SymbolKind.Method);
        });

        Parallel.For(0, 32, _ =>
        {
            Assert.True(analyzer.TryEnsureInitialized());
            Assert.Single(analyzer.SyntaxTreeActions);
            Assert.True(analyzer.ConcurrentExecutionEnabled);
            Assert.Single(analyzer.SymbolActions);
        });
        Assert.Equal(1, attempts);
    }

    [Fact]
    public void GeneratedTypeSuppressesNestedCallbacksAndSourceReports()
    {
        const string source = """
            import System.CodeDom.Compiler.*

            [GeneratedCode("test", "1")]
            class Generated {
                func Hidden() { Hidden() }
            }
            class Authored {
                func Visible() { Visible() }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var symbols = new List<string>();
        var nodes = new List<string>();
        var analyzer = new Analyzer(context =>
        {
            context.ConfigureGeneratedCodeAnalysis(GeneratedCodeAnalysisFlags.None);
            context.RegisterSymbolAction(c => symbols.Add(c.Symbol.Name), SymbolKind.Type);
            context.RegisterSyntaxNodeAction(c => nodes.Add(c.Node.ToString()), SyntaxKind.MethodDeclaration);
            context.RegisterCompilationAction(c =>
            {
                foreach (var name in new[] { "Hidden", "Visible" })
                {
                    var span = new TextSpan(source.IndexOf(name, StringComparison.Ordinal), name.Length);
                    c.ReportDiagnostic(Diagnostic.Create(Rule, Location.Create(tree, span), name));
                }
            });
        });

        var result = analyzer.AnalyzeWithResult(compilation, null, default);
        Assert.True(result.Succeeded);
        Assert.Equal("Authored", Assert.Single(symbols));
        Assert.Contains("Visible", Assert.Single(nodes));
        Assert.Equal("Visible", Assert.Single(Assert.Single(result.Diagnostics).GetMessageArgs()));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FailedInitializationDiscardsPartialStateAndAllowsRetry(bool cancel)
    {
        var attempts = 0;
        var calls = 0;
        Exception failure = cancel ? new OperationCanceledException() : new InvalidOperationException();
        var analyzer = new Analyzer(context =>
        {
            if (++attempts == 1)
            {
                context.EnableConcurrentExecution();
                context.ConfigureGeneratedCodeAnalysis(GeneratedCodeAnalysisFlags.None);
                context.RegisterCompilationAction(_ => calls += 100);
                throw failure;
            }
            context.RegisterCompilationAction(_ => calls++);
        });

        if (cancel)
            Assert.Same(failure, Assert.Throws<OperationCanceledException>(() => analyzer.TryEnsureInitialized()));
        else
        {
            Assert.False(analyzer.TryEnsureInitialized(out var error));
            Assert.Same(failure, error);
        }

        Assert.Empty(analyzer.CompilationActions);
        var compilation = CreateCompilation(SyntaxTree.ParseText("class A {}", path: "A.g.rvn"));
        Assert.Empty(analyzer.Analyze(compilation));
        Assert.Empty(analyzer.Analyze(compilation));
        Assert.Equal(2, attempts);
        Assert.Equal(2, calls);
        Assert.False(analyzer.ConcurrentExecutionEnabled);
        Assert.True(analyzer.ShouldAnalyzeTree(compilation.SyntaxTrees.Single(), compilation));
    }

    [Fact]
    public void DispatchesRegisteredKindsForEachTreeAndForSelectedTree()
    {
        var first = SyntaxTree.ParseText("class A { func One() -> unit { One() } }", path: "A.rvn");
        var second = SyntaxTree.ParseText("class B { func Two() -> unit { Two() } }", path: "B.rvn");
        var compilation = CreateCompilation(first, second);
        var calls = new List<string>();
        var analyzer = new Analyzer(context =>
        {
            context.EnableConcurrentExecution();
            context.RegisterCompilationAction(c => calls.Add(c.SyntaxTree?.FilePath ?? "all"));
            context.RegisterSyntaxTreeAction(c => calls.Add(c.SyntaxTree.FilePath));
            context.RegisterSymbolAction(c => calls.Add(c.Symbol.Name), SymbolKind.Type);
            context.RegisterSyntaxNodeAction(c => calls.Add(c.Node.Kind.ToString()), SyntaxKind.MethodDeclaration);
            context.RegisterOperationAction(c => calls.Add(c.Operation.Syntax.ToString().Trim()), OperationKind.Invocation);
        });

        Assert.Empty(analyzer.Analyze(compilation));
        Assert.True(analyzer.ConcurrentExecutionEnabled);
        Assert.Equal(["all", "A.rvn", "A", "MethodDeclaration", "One()", "B.rvn", "B", "MethodDeclaration", "Two()"], calls);
        calls.Clear();
        Assert.Empty(analyzer.Analyze(compilation, second));
        Assert.Equal(["B.rvn", "B.rvn", "B", "MethodDeclaration", "Two()"], calls);
    }

    [Fact]
    public void CallbackFailuresPreserveOrderedDiagnosticsAndOriginButCancellationEscapes()
    {
        var tree = SyntaxTree.ParseText("class Example {}");
        var compilation = CreateCompilation(tree);
        var analyzer = new Analyzer(context =>
        {
            context.RegisterCompilationAction(_ => throw new InvalidOperationException());
            context.RegisterSyntaxTreeAction(c =>
            {
                foreach (var start in new[] { 6, 0 })
                    c.ReportDiagnostic(Diagnostic.Create(Rule, Location.Create(tree, new TextSpan(start, 1)), start));
            });
        });

        var result = analyzer.AnalyzeWithResult(compilation, null, default);
        Assert.False(result.Succeeded);
        Assert.Equal([0, 6], result.Diagnostics.Select(d => d.Location.SourceSpan.Start));
        Assert.All(result.Diagnostics, d =>
        {
            Assert.Equal(typeof(Analyzer).FullName, d.Properties["Raven.AnalyzerName"]);
            Assert.Equal(d.Location.SourceSpan.Start, Assert.Single(d.GetMessageArgs()));
        });

        var canceled = new Analyzer(c => c.RegisterSyntaxTreeAction(_ => throw new OperationCanceledException()));
        Assert.Throws<OperationCanceledException>(() => canceled.AnalyzeWithResult(compilation, null, default));
    }

    [Theory]
    [InlineData(GeneratedCodeAnalysisFlags.None, 0, 0)]
    [InlineData(GeneratedCodeAnalysisFlags.Analyze, 1, 0)]
    [InlineData(GeneratedCodeAnalysisFlags.ReportDiagnostics, 0, 1)]
    [InlineData(GeneratedCodeAnalysisFlags.Analyze | GeneratedCodeAnalysisFlags.ReportDiagnostics, 1, 1)]
    public void GeneratedTreeOverridesSeparateExecutionFromReporting(GeneratedCodeAnalysisFlags flags, int calls, int reports)
    {
        var tree = SyntaxTree.ParseText("class Example {}", path: "Custom.rvn");
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithGeneratedCodeOptions(ImmutableDictionary<string, bool>.Empty.Add(Path.GetFullPath(tree.FilePath), true));
        var compilation = Compilation.Create("Generated", [tree], [], options);
        var count = 0;
        var analyzer = new Analyzer(context =>
        {
            context.ConfigureGeneratedCodeAnalysis(flags);
            context.RegisterCompilationAction(c => c.ReportDiagnostic(
                Diagnostic.Create(Rule, Location.Create(tree, new TextSpan(0, 1)), "generated")));
            context.RegisterSyntaxTreeAction(_ => count++);
        });

        var result = analyzer.AnalyzeWithResult(compilation, null, default);
        Assert.True(result.Succeeded);
        Assert.Equal(calls, count);
        Assert.Equal(reports, result.Diagnostics.Length);
    }
}
