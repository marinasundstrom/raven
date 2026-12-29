using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

public sealed class WorkspaceDocumentDiagnosticsTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DocumentQueriesSeparateSemanticErrorsByTree()
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("App",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)).Projects.Single();
        foreach (var path in TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0")))
            project = project.AddMetadataReference(MetadataReference.CreateFromFile(path));
        var first = project.AddDocument("a.rvn", SourceText.From("class First { func Read() -> MissingFirst => 1 }"));
        var second = first.Project.AddDocument("b.rvn", SourceText.From("class Second { func Read() -> MissingSecond => 2 }"));
        workspace.OpenSolution(second.Solution);
        foreach (var doc in workspace.CurrentSolution.Projects.Single().Documents)
        {
            Assert.Empty(workspace.GetDocumentSyntaxDiagnostics(project.Id, doc.Id));
            var diagnostics = workspace.GetDocumentDiagnostics(project.Id, doc.Id);
            Assert.Contains(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
            Assert.All(diagnostics, d => Assert.Same(doc.SyntaxTree, d.Location.SourceTree));
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("[LocalMacro]\nclass Support {}")]
    [InlineData("[LocalMacro]\nclass Support {}\nfunc Main() -> int => 0")]
    [InlineData("[LocalMacro]\nclass Support {}\nclass Example { public func M() -> {} }")]
    public void SyntaxDiagnosticsInspectTheAuthoredMacroDocument(string source)
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single().AddDocument("a.rvn", SourceText.From(source));
        workspace.OpenSolution(doc.Solution);
        var expected = doc.SyntaxTree!.GetDiagnostics().Select(d => (d.Id, d.Location.SourceSpan)).ToArray();
        if (source.Contains("Example", StringComparison.Ordinal))
            Assert.NotEmpty(expected);
        var actual = workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id);
        Assert.Equal(expected, actual.Select(d => (d.Id, d.Location.SourceSpan)));
        Assert.All(actual, d => Assert.Same(doc.SyntaxTree, d.Location.SourceTree));
    }

    [Fact, Trait("Target", "Shared")]
    public void SyntaxDiagnosticsRespectSuppressionAndEdits()
    {
        var workspace = new AdhocWorkspace();
        var options = new CompilationOptions().WithSpecificDiagnosticOption("*", ReportDiagnostic.Suppress);
        var doc = workspace.CurrentSolution.AddProject("App", compilationOptions: options).Projects.Single()
            .AddDocument("a.rvn", SourceText.From("class Example { public func M() -> {} }"));
        workspace.OpenSolution(doc.Solution);
        Assert.Empty(workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id));
        var include = new CompilationWithAnalyzersOptions(reportSuppressedDiagnostics: true);
        var diagnostics = workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id, include);
        Assert.NotEmpty(diagnostics);
        Assert.All(diagnostics, d => Assert.True(d.IsSuppressed));
        workspace.OpenSolution(doc.WithText(SourceText.From("class Example {}")).Solution);
        Assert.Empty(workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id, include));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void CancellationPrecedesCompilationAndInvalidDocumentsAreRejected(bool syntaxOnly)
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From("class C {}"));
        var other = doc.Project.AddDocument("b.txt", SourceText.From("text"));
        workspace.OpenSolution(other.Solution.AddProjectReference(doc.Project.Id, new ProjectReference(doc.Project.Id)));
        void Query(DocumentId id, CancellationToken token)
        {
            if (syntaxOnly)
                workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, id, cancellationToken: token);
            else
                workspace.GetDocumentDiagnostics(doc.Project.Id, id, cancellationToken: token);
        }
        Assert.Throws<InvalidOperationException>(() => Query(other.Id, default));
        Assert.Throws<ArgumentException>("documentId", () => Query(DocumentId.CreateNew(doc.Project.Id), default));
        Assert.Throws<OperationCanceledException>(() => Query(doc.Id, new CancellationToken(true)));
        if (syntaxOnly)
            Assert.Empty(workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id));
    }

    [Fact, Trait("Target", "Shared")]
    public void RepeatedQueriesReuseDirectivesButReapplySeverity()
    {
        const string broken = "class Example { public func M() -> {} }";
        var id = SyntaxTree.ParseText(broken).GetDiagnostics().First().Id;
        var options = new CompilationOptions().WithSpecificDiagnosticOption(id, ReportDiagnostic.Warn);
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("App", compilationOptions: options).Projects.Single()
            .AddDocument("a.rvn", SourceText.From($"#pragma warning disable {id}\n{broken}"));
        workspace.OpenSolution(doc.Solution);
        var include = new CompilationWithAnalyzersOptions(reportSuppressedDiagnostics: true);
        for (var i = 0; i < 2; i++)
        {
            var results = workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id, include);
            Assert.Contains(results, d => d.Id == id && d.Severity == DiagnosticSeverity.Warning && d.IsSuppressed);
        }

        var updated = doc.Project.WithCompilationOptions(options.WithSpecificDiagnosticOption(id, ReportDiagnostic.Error));
        workspace.OpenSolution(updated.Solution);
        Assert.Same(doc.SyntaxTree, workspace.CurrentSolution.GetDocument(doc.Id)!.SyntaxTree);
        var errors = workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id);
        Assert.Contains(errors, d => d.Id == id && d.Severity == DiagnosticSeverity.Error && !d.IsSuppressed);
    }

    [Fact, Trait("Target", "Shared")]
    public void MultipleParseErrorsRemainOrderedWithoutDuplicatesOrLoss()
    {
        var workspace = new AdhocWorkspace();
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single()
            .AddDocument("a.rvn", SourceText.From("class A { func A() -> {} }\nclass B { func B() -> {} }"));
        workspace.OpenSolution(doc.Solution);
        var expected = doc.SyntaxTree!.GetDiagnostics().OrderBy(d => d, DiagnosticComparer.Instance).ToArray();
        Assert.True(expected.Length > 1);
        Assert.Equal(expected, workspace.GetDocumentSyntaxDiagnostics(doc.Project.Id, doc.Id).ToArray());
    }
}
