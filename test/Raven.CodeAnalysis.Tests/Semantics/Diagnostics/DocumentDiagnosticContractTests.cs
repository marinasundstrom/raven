using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class DocumentDiagnosticContractTests
{
    [Theory]
    [InlineData(null)]
    [InlineData("same.rvn")]
    public void IdentityWinsOverOtherTreesWithTheSamePath(string? path)
    {
        var first = SyntaxTree.ParseText("class First {}", path: path);
        var second = SyntaxTree.ParseText("class Second {}", path: path);
        var compilation = Compilation.Create("documents", [first, second]);
        var services = new Services();
        var result = compilation.CollectDocumentDiagnostics(services, second);
        Assert.Same(second, Assert.Single(services.Requests));
        Assert.Same(second, Assert.Single(result).Location.SourceTree);
    }

    [Fact]
    public void MacroDiagnosticsNeverComeFromAnotherOwnedTreeWithTheSamePath()
    {
        var first = SyntaxTree.ParseText("[LocalMacro] class First {}");
        var second = SyntaxTree.ParseText("[LocalMacro] class Second {}");
        var compilation = Compilation.Create("documents", []).AddMacroSyntaxTrees(first, second);
        var services = new Services { MacroPartitionDiagnostics = [At(first), At(second)] };
        var result = compilation.CollectDocumentDiagnostics(services, second);
        Assert.Same(second, Assert.Single(result).Location.SourceTree);
        Assert.Empty(services.Requests);
    }

    [Theory]
    [InlineData(null)]
    [InlineData("same.rvn")]
    public void MixedDocumentSelectsBothOfItsProjections(string? path)
    {
        var authored = SyntaxTree.ParseText("[LocalMacro] class M {}\nclass Consumer {}", path: path);
        var partition = LocalMacroSyntaxClassifier.Partition(authored);
        var consumer = Assert.IsType<SyntaxTree>(partition.ConsumerTree);
        var macro = Assert.IsType<SyntaxTree>(partition.MacroTree);
        var unrelated = SyntaxTree.ParseText("class Other {}", path: path);
        var sibling = SyntaxTree.ParseText("[LocalMacro] class N {}", path: path);
        var compilation = Compilation.Create("documents", [unrelated, consumer]).AddMacroSyntaxTrees(sibling, macro);
        var services = new Services { MacroPartitionDiagnostics = [At(sibling), At(macro)] };
        var result = compilation.CollectDocumentDiagnostics(services, authored);
        Assert.Same(consumer, Assert.Single(services.Requests));
        Assert.Equal(2, result.Length);
        Assert.Contains(result, d => ReferenceEquals(d.Location.SourceTree, consumer));
        Assert.Contains(result, d => ReferenceEquals(d.Location.SourceTree, macro));
    }

    [Fact]
    public void IdenticalMixedDocumentsStillOwnDistinctProjections()
    {
        const string text = "[LocalMacro] class M {}\nclass Consumer {}";
        var first = LocalMacroSyntaxClassifier.Partition(SyntaxTree.ParseText(text));
        var authored = SyntaxTree.ParseText(text);
        var second = LocalMacroSyntaxClassifier.Partition(authored);
        var compilation = Compilation.Create("documents", [first.ConsumerTree!, second.ConsumerTree!])
            .AddMacroSyntaxTrees(first.MacroTree!, second.MacroTree!);

        var trees = compilation.GetDocumentSemanticTrees(authored);
        Assert.Equal(2, trees.Length);
        Assert.Same(second.ConsumerTree, trees[0]);
        Assert.Same(second.MacroTree, trees[1]);
    }

    [Fact]
    public void MatchingContentPrefersTheRequestedPath()
    {
        var first = SyntaxTree.ParseText("class A {}", path: "other.rvn");
        var second = SyntaxTree.ParseText("class A {}", path: "source.rvn");
        var compilation = Compilation.Create("documents", [first, second]);
        var authored = SyntaxTree.ParseText("class A {}", path: "SOURCE.rvn");
        Assert.Same(second, Assert.Single(compilation.GetDocumentSemanticTrees(authored)));
        Assert.Throws<ArgumentException>("syntaxTree", () =>
            compilation.CollectDocumentDiagnostics(new Services(), SyntaxTree.ParseText("class B {}", path: "source.rvn")));
    }

    [Fact]
    public void SetupFailurePrecedesLookupAndIsNeverSuppressed()
    {
        var tree = SyntaxTree.ParseText("class A {}");
        var options = CompilationOptions.DotNet.WithSpecificDiagnosticOption("*", ReportDiagnostic.Suppress);
        var compilation = Compilation.Create("documents", [], options);
        var failure = At(tree);
        var services = new Services { Failure = failure };
        Assert.Same(failure, Assert.Single(compilation.CollectDocumentDiagnostics(services, tree)));
        Assert.Empty(services.Requests);
        Assert.Throws<OperationCanceledException>(() =>
            compilation.CollectDocumentDiagnostics(services, tree, cancellationToken: new CancellationToken(true)));
    }

    [Fact]
    public void SyntaxAndSemanticDiagnosticsShareTheSameOptions()
    {
        var tree = SyntaxTree.ParseText("class Example { public func M() -> {} }");
        var options = CompilationOptions.DotNet.WithSpecificDiagnosticOption("*", ReportDiagnostic.Suppress);
        var compilation = Compilation.Create("documents", [tree], options);
        var services = new Services();
        Assert.Empty(compilation.CollectDocumentDiagnostics(services, tree));
        var reported = compilation.CollectDocumentDiagnostics(services, tree,
            new CompilationWithAnalyzersOptions(reportSuppressedDiagnostics: true));
        Assert.Contains(reported, d => d.Id == "TEST");
        Assert.Contains(reported, d => d.Id != "TEST");
        Assert.All(reported, d => Assert.True(d.IsSuppressed));
        Assert.Equal(reported.OrderBy(d => d, DiagnosticComparer.Instance), reported);
    }

    private static Diagnostic At(SyntaxTree tree) =>
        Diagnostic.Create(DiagnosticDescriptor.Create("TEST", "title", null, "", "message", "test", DiagnosticSeverity.Warning),
            Location.Create(tree, new TextSpan(0, 1)));

    private sealed class Services : DocumentDiagnosticServices
    {
        internal List<SyntaxTree> Requests { get; } = [];
        internal Diagnostic? Failure { get; init; }
        public ImmutableArray<Diagnostic> MacroPartitionDiagnostics { get; init; } = [];
        public Diagnostic? GetDocumentSetupDiagnostic() => Failure;

        public IImmutableList<Diagnostic> GetSemanticDiagnostics(SyntaxTree tree, CancellationToken cancellationToken)
        {
            Requests.Add(tree);
            return ImmutableList.Create(At(tree));
        }
    }
}
