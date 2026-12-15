using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class LocalMacroReuseContractTests
{
    private const string Source = "import System.*\nmacro Answer() { expand 42 }";

    [Theory]
    [InlineData("func Main() { Answer!() }", true)]
    [InlineData("func Main() { Answer() }", false)]
    [InlineData("func Main() { if !ready() {} }", false)]
    [InlineData("#[Trace] class C {}", true)]
    public void OnlyMacroUsesRequireActivation(string consumer, bool expected)
    {
        var compilation = Compilation.Create("Test", [SyntaxTree.ParseText(consumer)]);
        Assert.False(compilation.RequiresLocalMacroActivation());
        Assert.Equal(expected, compilation.AddMacroSyntaxTrees(SyntaxTree.ParseText(Source)).RequiresLocalMacroActivation());
    }

    [Fact]
    public void ReuseChecksContentOffsetsPathsOptionsAndReferences()
    {
        var compilation = Compilation.Create("Test");
        var tree = SyntaxTree.ParseText(Source, path: "macro.rvn");
        var previous = compilation.AddMacroSyntaxTrees(tree);
        Compilation Next(string source, string path = "macro.rvn", ParseOptions? options = null) =>
            compilation.AddMacroSyntaxTrees(SyntaxTree.ParseText(source, options, path: path));

        Assert.True(previous.HasEquivalentLocalMacroPartition(previous));
        Assert.True(Next(Source).HasEquivalentLocalMacroPartition(previous));
        Assert.False(Next(Source.Replace("42", "43")).HasEquivalentLocalMacroPartition(previous));
        Assert.False(Next(Source.Replace("System", "OtherX")).HasEquivalentLocalMacroPartition(previous));
        Assert.False(Next(" " + Source).HasEquivalentLocalMacroPartition(previous));
        Assert.False(Next(Source, "other.rvn").HasEquivalentLocalMacroPartition(previous));
        Assert.False(Next(Source, options: new ParseOptions().WithPreprocessorSymbols(["OTHER"])).HasEquivalentLocalMacroPartition(previous));
        Assert.False(compilation.HasEquivalentLocalMacroPartition(previous));
        Assert.False(previous.AddReferences(MetadataReference.CreateFromFile(typeof(object).Assembly.Location))
            .HasEquivalentLocalMacroPartition(previous));
        Assert.False(Compilation.Create("Test").AddMacroSyntaxTrees(tree).HasEquivalentLocalMacroPartition(previous));
    }

    [Fact]
    public void OnlyAnEquivalentIncrementalSnapshotAdoptsThePublishedPartition()
    {
        var seed = Compilation.Create("Test");
        Compilation Next(string source) => seed.AddMacroSyntaxTrees(SyntaxTree.ParseText(source));
        var previous = Next(Source);
        var unchanged = Next(Source);
        unchanged.TransferIncrementalStateFrom(previous, new([], []));
        Assert.False(unchanged.HasReusedLocalMacroPartition);

        previous.StoreLocalMacroPartition(new(null, [], previous.MacroSyntaxTrees));
        var reused = Next(Source);
        reused.TransferIncrementalStateFrom(previous, new([], []));
        Assert.True(reused.HasReusedLocalMacroPartition);
        var successor = Next(Source);
        successor.TransferIncrementalStateFrom(reused, new([], []));
        Assert.True(successor.HasReusedLocalMacroPartition);
        var edited = Next(Source.Replace("42", "43"));
        edited.TransferIncrementalStateFrom(reused, new([], []));
        Assert.False(edited.HasReusedLocalMacroPartition);
    }

    [Fact]
    public void MixedDiagnosticsFollowTheirOwnFileAcrossBothProjections()
    {
        SyntaxTree Tree() => SyntaxTree.ParseText(Source, path: "same.rvn");
        SyntaxTree[] authored = [Tree(), Tree()];
        SyntaxTree[] masked = [Tree(), Tree()];
        SyntaxTree[] lowered = [Tree(), Tree()];
        SyntaxTree[] current = [Tree(), Tree()];
        var span = new TextSpan(1, 2);
        var descriptor = DiagnosticDescriptor.Create("TEST001", "Title", null, "", "{0}", "Test", DiagnosticSeverity.Error);
        var properties = ImmutableDictionary<string, string?>.Empty.Add("key", "value");
        Diagnostic At(SyntaxTree? tree) => new(descriptor, tree?.GetLocation(span) ?? Location.None,
            ["message"], DiagnosticSeverity.Warning, true, properties);
        ImmutableArray<Diagnostic> diagnostics =
            [At(authored[1]), At(authored[1]), At(null), At(masked[0]), At(lowered[1]), At(Tree())];
        var artifact = new Compilation.LocalMacroPartitionArtifact(null, diagnostics, authored, masked, lowered);

        var results = artifact.GetDiagnostics(current);
        Assert.Equal(diagnostics.Length, results.Length);
        Assert.Same(current[1], results[0].Location.SourceTree);
        Assert.Same(current[1], results[1].Location.SourceTree);
        Assert.Same(diagnostics[2], results[2]);
        Assert.Same(current[0], results[3].Location.SourceTree);
        Assert.Same(current[1], results[4].Location.SourceTree);
        Assert.Same(diagnostics[5], results[5]);
        Assert.Same(authored[1], diagnostics[0].Location.SourceTree);
        Assert.Equal(span, results[0].Location.SourceSpan);
        Assert.Same(descriptor, results[0].Descriptor);
        Assert.Equal(DiagnosticSeverity.Warning, results[0].Severity);
        Assert.True(results[0].IsSuppressed);
        Assert.Equal("message", Assert.Single(results[0].GetMessageArgs()));
        Assert.Equal("value", results[0].Properties["key"]);
        Assert.True(diagnostics == artifact.GetDiagnostics([]));
    }
}
