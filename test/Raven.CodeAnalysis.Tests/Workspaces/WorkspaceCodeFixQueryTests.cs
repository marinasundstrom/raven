using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class WorkspaceCodeFixQueryTests
{
    private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create(
        "AN9170", "Rename", null, "", "Rename", "Testing", DiagnosticSeverity.Warning);

    private static (AdhocWorkspace Workspace, Document Document) Create()
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("First").Projects.Single()
            .AddAnalyzerReference(new AnalyzerReference(new RenameAnalyzer()))
            .AddDocument("a.rvn", SourceText.From("class A {}"), Path.GetFullPath("a.rvn"));
        workspace.OpenSolution(doc.Solution);
        return (workspace, doc);
    }

    [Theory]
    [InlineData(FixAllScope.Document, false, false)]
    [InlineData(FixAllScope.Project, true, false)]
    [InlineData(FixAllScope.Solution, true, true)]
    public void BatchFixesRespectScopeAndEquivalenceKey(FixAllScope scope, bool sibling, bool other)
    {
        var (workspace, first) = Create();
        var second = first.Project.AddDocument("b.rvn", SourceText.From("class B {}"));
        var third = second.Solution.AddProject("Other").Projects.Single(p => p.Name == "Other")
            .AddAnalyzerReference(new AnalyzerReference(new RenameAnalyzer()))
            .AddDocument("c.rvn", SourceText.From("class C {}"));
        workspace.OpenSolution(third.Solution);

        var action = workspace.GetFixAll(first.Project.Id, new RenameProvider(), scope, "Y", first.Id);
        Assert.NotNull(action);
        var updated = action.GetChangedSolution(workspace.CurrentSolution);
        Assert.Equal("class Y {}", updated.GetDocument(first.Id)!.Text.ToString());
        Assert.Equal(sibling ? "class Y {}" : "class B {}", updated.GetDocument(second.Id)!.Text.ToString());
        Assert.Equal(other ? "class Y {}" : "class C {}", updated.GetDocument(third.Id)!.Text.ToString());
        Assert.Equal("class A {}", workspace.CurrentSolution.GetDocument(first.Id)!.Text.ToString());
    }

    [Fact]
    public void SuppliedDiagnosticsResolveByIdentityThenPathAndDeduplicateProviders()
    {
        var (workspace, doc) = Create();
        var sibling = doc.Project.AddDocument("b.rvn", SourceText.From("class B {}"), doc.FilePath);
        workspace.OpenSolution(sibling.Solution);
        var provider = new RenameProvider();
        var span = new TextSpan(6, 1);
        var first = Diagnostic.Create(Rule, Location.Create(doc.SyntaxTree!, span));
        var second = Diagnostic.Create(Rule, Location.Create(sibling.SyntaxTree!, span));
        var external = Diagnostic.Create(Rule, Location.Create("a.rvn", span, default));
        var diagnostics = new[] { first, second, external, Diagnostic.Create(Rule, Location.None) };
        var fixes = workspace.GetCodeFixes(doc.Project.Id, [provider, provider], diagnostics);

        Assert.Equal(6, fixes.Length);
        Assert.All(fixes.Where(f => ReferenceEquals(f.Diagnostic, first)), f => Assert.Equal(doc.Id, f.DocumentId));
        Assert.All(fixes.Where(f => ReferenceEquals(f.Diagnostic, second)), f => Assert.Equal(sibling.Id, f.DocumentId));
        Assert.Equal(new[] { "X", "Y" }, fixes.Where(f => ReferenceEquals(f.Diagnostic, external)).Select(f => f.Action.Title));
        Assert.Equal(new[] { 4, 4, 4 }, provider.ContextSizes);
    }

    [Fact]
    public void IterationLimitPublishesTheLastAcceptedEdit()
    {
        var (workspace, doc) = Create();
        var result = workspace.ApplyCodeFixes(doc.Project.Id, [new RenameProvider()], f => f.Action.Title == "Y", maxIterations: 1);
        Assert.Equal(1, result.AppliedFixCount);
        Assert.Equal("Y", Assert.Single(result.AppliedFixes).Action.Title);
        Assert.Equal("class Y {}", result.Solution.GetDocument(doc.Id)!.Text.ToString());
        Assert.Same(result.Solution, workspace.CurrentSolution);
    }

    [Fact]
    public void AppliesOneChangeAtATimeAndReanalyzes()
    {
        var (workspace, doc) = Create();
        var second = doc.Project.AddDocument("b.rvn", SourceText.From("class B {}"));
        workspace.OpenSolution(second.Solution);
        var result = workspace.ApplyCodeFixes(doc.Project.Id, [new RenameProvider()]);
        Assert.Equal(2, result.AppliedFixCount);
        Assert.All(result.Solution.Projects.Single().Documents, d => Assert.Equal("class X {}", d.Text.ToString()));
    }

    [Fact]
    public void EmptyDiscoveryStillHonorsCancellation()
    {
        var (workspace, doc) = Create();
        var token = new CancellationToken(true);
        Assert.Throws<OperationCanceledException>(() =>
            workspace.GetCodeFixes(doc.Project.Id, [], Array.Empty<Diagnostic>(), token));
    }

    [Fact]
    public void RejectsWrongDocumentScopeAndInvalidLimits()
    {
        var (workspace, doc) = Create();
        var provider = new RenameProvider();
        Assert.Throws<ArgumentException>("documentId", () =>
            workspace.GetFixAll(doc.Project.Id, provider, FixAllScope.Document, "X", DocumentId.CreateNew(doc.Project.Id)));
        Assert.Throws<ArgumentOutOfRangeException>("maxIterations", () =>
            workspace.ApplyCodeFixes(doc.Project.Id, [provider], maxIterations: 0));
    }

    private sealed class RenameAnalyzer : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context) => context.RegisterSyntaxTreeAction(action =>
        {
            var text = action.SyntaxTree.GetText().ToString();
            if (text is "class A {}" or "class B {}" or "class C {}")
                action.ReportDiagnostic(Diagnostic.Create(Rule, Location.Create(action.SyntaxTree, new TextSpan(6, 1))));
        });
    }

    private sealed class RenameProvider : CodeFixProvider
    {
        public override IEnumerable<string> FixableDiagnosticIds => ["an9170", "*"];
        public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;
        public List<int> ContextSizes { get; } = [];

        public override void RegisterCodeFixes(CodeFixContext context)
        {
            if (context.Diagnostic.Id != Rule.Id)
                return;
            ContextSizes.Add(context.Diagnostics.Length);
            foreach (var name in new[] { "Y", "X" })
                context.RegisterCodeFix(CodeAction.CreateTextChange(name, context.Document.Id,
                    new TextChange(context.Diagnostic.Location.SourceSpan, name), name));
        }
    }
}
