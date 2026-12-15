using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompilationDiagnosticCollectionTests
{
    [Fact]
    public void FullCollectionIncludesAllSourcesButTreeRequestsStayLocal()
    {
        var first = SyntaxTree.ParseText("class A {}");
        var second = SyntaxTree.ParseText("class B {}");
        var macro = SyntaxTree.ParseText("[LocalMacro] class M {}");
        var compilation = Compilation.Create("collection", [first, second], CompilationOptions.DotNet.WithAllowUnsafe(true))
            .AddMacroSyntaxTrees(macro).WithGeneratorDiagnostics([Issue("GEN")]);
        var services = new Services
        {
            Target = Issue("TARGET"),
            MacroPartitionDiagnostics = [Issue("MACRO", macro)],
            RegistryDiagnostics = [Issue("R1", first), Issue("R2", second)],
            EntryPoints = [Issue("E1", first), Issue("E2", second)],
            Model = tree => ImmutableList.Create(Issue(ReferenceEquals(tree, first) ? "A" : "B", tree))
        };
        var all = compilation.CollectCompilationDiagnostics(services, null);
        string[] expected = ["A", "B", "GEN", "TARGET", "MACRO", "R1", "R2", "E1", "E2", CompilerDiagnostics.UnsafeModeEnabled.Id];
        Assert.Equal(expected.Order(), all.Select(d => d.Id).Order());
        Assert.Equal(all.OrderBy(d => d, DiagnosticComparer.Instance), all);
        Assert.Equal(0, services.EntryPointQueries);
        Assert.Equal(2, services.ModelQueries);

        var local = compilation.CollectCompilationDiagnostics(services, second);
        Assert.Equal(new[] { "B", "E2", "R2" }, local.Select(d => d.Id).Order());
        Assert.Equal(3, services.ModelQueries);
        var macroOnly = compilation.CollectCompilationDiagnostics(services, macro);
        Assert.Equal("MACRO", Assert.Single(macroOnly).Id);
        Assert.Equal(3, services.ModelQueries);
    }

    [Theory]
    [InlineData(OutputKind.ConsoleApplication, false, 1, 1)]
    [InlineData(OutputKind.ConsoleApplication, true, 1, 0)]
    [InlineData(OutputKind.DynamicallyLinkedLibrary, false, 0, 0)]
    public void EntryPointRequiredOnlyForConsoleApplications(OutputKind kind, bool hasEntryPoint, int queries, int count)
    {
        var compilation = Compilation.Create("collection", [], CompilationOptions.DotNet.WithOutputKind(kind));
        var services = new Services { EntryPoint = hasEntryPoint };
        var result = compilation.CollectCompilationDiagnostics(services, null);
        Assert.Equal(count, result.Length);
        Assert.All(result, d => Assert.Equal(CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id, d.Id));
        Assert.Equal(queries, services.EntryPointQueries);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void FileScopeErrorsIdentifyOnlyTheFirstExecutableStatementPerFile(int count)
    {
        var trees = Enumerable.Range(0, count).Select(i =>
            SyntaxTree.ParseText($"func F{i}() {{}}\nlet a = 1\nlet b = 2", path: $"{i}.rvn")).ToArray();
        var compilation = Compilation.Create("collection", trees).AddSyntaxTrees(SyntaxTree.ParseText("func Helper() {}"));
        var services = new Services { EntryPoint = true };
        var diagnostics = compilation.CollectCompilationDiagnostics(services, null);
        Assert.Equal(count > 1 ? count : 0, diagnostics.Length);
        if (count > 1)
        {
            foreach (var tree in trees)
            {
                var diagnostic = Assert.Single(diagnostics.Where(d => ReferenceEquals(d.Location.SourceTree, tree)));
                Assert.Equal(CompilerDiagnostics.FileScopedCodeMultipleFiles.Id, diagnostic.Id);
                Assert.Equal("let a = 1", tree.GetText().ToString(diagnostic.Location.SourceSpan).Trim());
            }
        }
        Assert.Equal(count + 1, services.GlobalQueries);
    }

    [Theory]
    [InlineData("async func F() { await Work() }", false, 0, false)]
    [InlineData("async func F() => await Work()", false, 0, false)]
    [InlineData("class C { async func F() => await Work() }", false, 0, false)]
    [InlineData("async func F() { async func G() { await Work() } }", false, 1, true)]
    [InlineData("async func F() {}", true, 1, false)]
    [InlineData("async func F() {}", false, 1, true)]
    public void AsyncWarningUsesSyntaxBeforeBinding(string source, bool boundAwait, int queries, bool keep)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("collection", [tree]);
        var warning = Diagnostic.Create(CompilerDiagnostics.AsyncLacksAwait,
            Location.Create(tree, new TextSpan(source.IndexOf("F()", StringComparison.Ordinal), 1)));
        foreach (var requested in new SyntaxTree?[] { null, tree })
        {
            var services = new Services { Model = _ => ImmutableList.Create(warning), BoundAwait = boundAwait, EntryPoint = true };
            var result = compilation.CollectCompilationDiagnostics(services, requested);
            Assert.Equal(keep, result.Contains(warning));
            Assert.Equal(queries, services.BoundQueries);
        }
    }

    [Fact]
    public void FatalSetupFailuresBypassSuppressionAndInvalidTreesAreRejected()
    {
        var tree = SyntaxTree.ParseText("class C {}");
        var options = CompilationOptions.DotNet.WithSpecificDiagnosticOption("*", ReportDiagnostic.Suppress);
        var compilation = Compilation.Create("collection", [tree], options);
        var failure = Issue("SETUP");
        var services = new Services { Failure = failure };
        Assert.Same(failure, Assert.Single(compilation.CollectCompilationDiagnostics(services, null)));
        Assert.Same(failure, Assert.Single(compilation.CollectCompilationDiagnostics(services, tree)));
        Assert.Throws<ArgumentException>("syntaxTree", () => compilation.CollectCompilationDiagnostics(services, SyntaxTree.ParseText("class C {}")));
        Assert.Throws<OperationCanceledException>(() => compilation.CollectCompilationDiagnostics(services, null, cancellationToken: new CancellationToken(true)));
        Assert.Equal(0, services.ModelQueries);
    }

    private static Diagnostic Issue(string id, SyntaxTree? tree = null) =>
        Diagnostic.Create(DiagnosticDescriptor.Create(id, "title", null, "", "message", "test", DiagnosticSeverity.Warning),
            tree is null ? Location.None : Location.Create(tree, new TextSpan(0, 1)));

    private sealed class Services : CompilationDiagnosticServices
    {
        internal Diagnostic? Failure { get; init; }
        internal Diagnostic? Target { get; init; }
        internal bool EntryPoint { get; init; }
        internal bool BoundAwait { get; init; }
        internal int EntryPointQueries { get; private set; }
        internal int GlobalQueries { get; private set; }
        internal int ModelQueries { get; private set; }
        internal int BoundQueries { get; private set; }
        internal Func<SyntaxTree, IImmutableList<Diagnostic>> Model { get; init; } = _ => ImmutableList<Diagnostic>.Empty;
        internal ImmutableArray<Diagnostic> EntryPoints { get; init; } = [];
        public ImmutableArray<Diagnostic> RegistryDiagnostics { get; init; } = [];
        public ImmutableArray<Diagnostic> MacroPartitionDiagnostics { get; init; } = [];
        public Diagnostic? GetSetupDiagnostic() => Failure;
        public Diagnostic? GetTargetDiagnostic() => Target;
        public ImmutableArray<Diagnostic> GetEntryPointDiagnostics(CancellationToken cancellationToken) => EntryPoints;

        public bool HasEntryPoint(CancellationToken cancellationToken)
        {
            EntryPointQueries++;
            return EntryPoint;
        }

        public IImmutableList<Diagnostic> GetModelDiagnostics(SyntaxTree tree, CancellationToken cancellationToken)
        {
            ModelQueries++;
            return Model(tree);
        }

        public IReadOnlyList<GlobalStatementSyntax> GetBindableGlobalStatements(CompilationUnitSyntax root)
        {
            GlobalQueries++;
            return root.Members.OfType<GlobalStatementSyntax>().ToArray();
        }

        public bool HasBoundAwaitOrTaskReturn(SyntaxTree tree, SyntaxNode declaration, SyntaxNode body)
        {
            BoundQueries++;
            return BoundAwait;
        }
    }
}
