using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class CodeActionContractTests
{
    private static readonly DiagnosticDescriptor Rule = DiagnosticDescriptor.Create(
        "TEST01", "Test", null, "", "Replace", "Test", DiagnosticSeverity.Warning);

    private static Document CreateDocument()
        => new Solution(HostServices.Default).AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From("abcdef"));

    private static Diagnostic At(Document document, int start, int length = 1)
        => Diagnostic.Create(Rule, Location.Create(document.SyntaxTree!, new TextSpan(start, length)));

    private static FixAllContext Context(Document document, CodeFixProvider provider, FixAllScope scope,
        ImmutableDictionary<DocumentId, ImmutableArray<Diagnostic>> diagnostics)
        => new(document.Solution, document.Project, document, provider, scope, "replace", diagnostics, default);

    [Fact]
    public void TextChangeEditsTheSuppliedSnapshotAndIgnoresRemovedDocuments()
    {
        var document = CreateDocument();
        var action = CodeAction.CreateTextChange("Change", document.Id, new TextChange(new TextSpan(1, 2), "X"));
        Assert.Null(action.EquivalenceKey);
        var next = document.WithText(SourceText.From("ABCDEF")).Solution;
        Assert.Equal("AXDEF", action.GetChangedSolution(next).GetDocument(document.Id)!.Text.ToString());
        var removed = next.RemoveDocument(document.Id);
        Assert.Same(removed, action.GetChangedSolution(removed));
        Assert.Equal("abcdef", document.Text.ToString());
    }

    [Fact]
    public void CustomActionReceivesSolutionAndCancellationToken()
    {
        var document = CreateDocument();
        var token = new CancellationToken(true);
        var action = CodeAction.Create("Check", (solution, actual) =>
        {
            Assert.Equal(token, actual);
            return solution;
        });
        Assert.Same(document.Solution, action.GetChangedSolution(document.Solution, token));
        Assert.Throws<ArgumentNullException>(() => action.GetChangedSolution(null!));
        Assert.Throws<ArgumentNullException>(() => CodeAction.Create(null!, (_, _) => document.Solution));
        Assert.Throws<ArgumentNullException>(() => CodeAction.Create("Bad", null!));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DefaultDiagnosticListFallsBackToTriggerButExplicitEmptyIsPreserved(bool useDefault)
    {
        var doc = CreateDocument();
        var trigger = At(doc, 0);
        var actions = new List<CodeAction>();
        var context = new CodeFixContext(doc, trigger, useDefault ? default : ImmutableArray<Diagnostic>.Empty, actions.Add, default);
        Assert.Equal(useDefault ? 1 : 0, context.Diagnostics.Length);
        Assert.Throws<ArgumentNullException>(() => context.RegisterCodeFix(null!));
        var action = CodeAction.Create("Action", (s, _) => s);
        context.RegisterCodeFix(action);
        Assert.Same(action, Assert.Single(actions));
        var provider = new ReplacementProvider();
        Assert.Equal(new CodeFix(doc.Id, trigger, action, provider), new CodeFix(doc.Id, trigger, action, provider));
    }

    [Fact]
    public void RefactoringRegistersForTheSelectedSpan()
    {
        var doc = CreateDocument();
        var span = new TextSpan(1, 2);
        var actions = new List<CodeAction>();
        var context = new CodeRefactoringContext(doc, span, actions.Add, default);
        Assert.Throws<ArgumentNullException>(() => context.RegisterRefactoring(null!));
        var provider = new SelectionProvider();
        provider.RegisterRefactorings(context);
        var item = new CodeRefactoring(doc.Id, context.Span, Assert.Single(actions), provider);
        Assert.Equal("aXdef", item.Action.GetChangedSolution(doc.Solution).GetDocument(item.DocumentId)!.Text.ToString());
    }

    [Theory]
    [InlineData(FixAllScope.Document, "Fix all in document")]
    [InlineData(FixAllScope.Project, "Fix all in project")]
    [InlineData(FixAllScope.Solution, "Fix all in solution")]
    public async Task BatchKeepsNonOverlappingEquivalentEdits(FixAllScope scope, string title)
    {
        var doc = CreateDocument();
        var provider = new ReplacementProvider();
        var entries = ImmutableDictionary<DocumentId, ImmutableArray<Diagnostic>>.Empty.Add(doc.Id, [At(doc, 0), At(doc, 2, 2), At(doc, 3)]);
        var context = Context(doc, provider, scope, entries);
        var fixer = WellKnownFixAllProviders.BatchFixer;
        Assert.Contains(scope, fixer.GetSupportedFixAllScopes());
        Assert.Contains("TEST01", fixer.GetSupportedFixAllDiagnosticIds(provider));
        var action = await fixer.GetFixAsync(context);
        Assert.Equal(title, action!.Title);
        Assert.Equal("replace", action.EquivalenceKey);
        var updated = action.GetChangedSolution(doc.Solution);
        Assert.Equal("XbcXef", updated.GetDocument(doc.Id)!.Text.ToString());
        Assert.Equal(3, provider.Seen.Count);
        Assert.All(provider.Seen, set => Assert.True(provider.Seen[0].Equals(set)));
        Assert.Throws<OperationCanceledException>(() => action.GetChangedSolution(doc.Solution, new CancellationToken(true)));
    }

    [Fact]
    public async Task BatchSeparatesProjectsAndSkipsMissingDocuments()
    {
        var first = CreateDocument();
        var id = ProjectId.CreateNew(first.Solution.Id);
        var second = first.Solution.AddProject(id, "Other").GetProject(id)!.AddDocument("b.rvn", SourceText.From("gh"));
        var provider = new ReplacementProvider();
        var entries = ImmutableDictionary<DocumentId, ImmutableArray<Diagnostic>>.Empty
            .Add(first.Id, [At(first, 1), At(first, 3)])
            .Add(second.Id, [At(second, 0)]);
        var context = Context(second, provider, FixAllScope.Solution, entries);
        Assert.Equal(3, (await context.GetAllDiagnosticsAsync()).Length);
        Assert.Single(await context.GetDocumentDiagnosticsAsync(second));
        Assert.Equal(2, (await context.GetProjectDiagnosticsAsync(first.Project)).Length);
        var action = await WellKnownFixAllProviders.BatchFixer.GetFixAsync(context);
        var result = action!.GetChangedSolution(second.Solution);
        Assert.Equal("aXcXef", result.GetDocument(first.Id)!.Text.ToString());
        Assert.Equal("Xh", result.GetDocument(second.Id)!.Text.ToString());
        Assert.Equal(new[] { 1, 2, 2 }, provider.Seen.Select(x => x.Length).Order());
        var removed = result.RemoveDocument(first.Id);
        Assert.Null(action.GetChangedSolution(removed).GetDocument(first.Id));
    }

    [Fact]
    public async Task NoActionForEmptyOrDetachedEntries()
    {
        var doc = CreateDocument();
        var entries = ImmutableDictionary<DocumentId, ImmutableArray<Diagnostic>>.Empty
            .Add(DocumentId.CreateNew(doc.Project.Id), [At(doc, 0)]);
        var context = Context(doc, new ReplacementProvider(), FixAllScope.Project, entries);
        Assert.Empty(await context.GetDocumentDiagnosticsAsync(doc));
        Assert.Null(await WellKnownFixAllProviders.BatchFixer.GetFixAsync(context));
    }

    [Fact]
    public async Task CancellationDuringLastActionStopsPublication()
    {
        using var source = new CancellationTokenSource();
        var doc = CreateDocument();
        var provider = new CancelingProvider(source);
        var entries = ImmutableDictionary<DocumentId, ImmutableArray<Diagnostic>>.Empty.Add(doc.Id, [At(doc, 0)]);
        var action = await WellKnownFixAllProviders.BatchFixer.GetFixAsync(Context(doc, provider, FixAllScope.Document, entries));
        Assert.Throws<OperationCanceledException>(() => action!.GetChangedSolution(doc.Solution, source.Token));
        Assert.Equal("abcdef", doc.Text.ToString());
    }

    private sealed class CancelingProvider(CancellationTokenSource source) : CodeFixProvider
    {
        public override IEnumerable<string> FixableDiagnosticIds => ["TEST01"];

        public override void RegisterCodeFixes(CodeFixContext context)
        {
            context.RegisterCodeFix(CodeAction.Create("Cancel", (solution, _) =>
            {
                source.Cancel();
                return solution.WithDocumentText(context.Document.Id, SourceText.From("X"));
            }, "replace"));
        }
    }

    private sealed class ReplacementProvider : CodeFixProvider
    {
        public List<ImmutableArray<Diagnostic>> Seen { get; } = [];

        public override IEnumerable<string> FixableDiagnosticIds => ["TEST01"];

        public override void RegisterCodeFixes(CodeFixContext context)
        {
            Seen.Add(context.Diagnostics);
            context.RegisterCodeFix(CodeAction.Create("Ignore", (s, _) => s, "ignored"));
            context.RegisterCodeFix(CodeAction.CreateTextChange("Replace", context.Document.Id,
                new TextChange(context.Diagnostic.Location.SourceSpan, "X"), "replace"));
        }
    }

    private sealed class SelectionProvider : CodeRefactoringProvider
    {
        public override void RegisterRefactorings(CodeRefactoringContext context)
            => context.RegisterRefactoring(CodeAction.CreateTextChange("Change", context.Document.Id, new TextChange(context.Span, "X")));
    }
}
