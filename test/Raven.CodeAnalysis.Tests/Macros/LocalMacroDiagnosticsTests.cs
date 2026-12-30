using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class LocalMacroDiagnosticsTests
{
    private static SyntaxTree Tree() => SyntaxTree.ParseText("macro M() { expand missing }", path: "same.rvn");

    private static Diagnostic Missing(SyntaxTree tree, int start = 1, string name = "missing") =>
        Diagnostic.Create(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext, tree.GetLocation(new TextSpan(start, 1)), name);

    [Fact]
    public void GeneratedAndLocationlessErrorsNeverTriggerAConsumerProbe()
    {
        var tree = Tree();
        var foreign = Missing(Tree());
        var noSource = Diagnostic.Create(foreign.Descriptor, Location.None, "missing");
        ImmutableArray<Diagnostic> diagnostics = [foreign, noSource];
        var enumerated = false;
        IEnumerable<Diagnostic> Probe()
        {
            enumerated = true;
            yield break;
        }

        var result = LocalMacroDiagnostics.RewriteDependencyCycles([tree], diagnostics, Probe());
        Assert.False(enumerated);
        Assert.True(diagnostics == result);
    }

    [Fact]
    public void OnlyAuthoredNamesResolvedByTheCombinedCompilationBecomeCycles()
    {
        var first = Tree();
        var other = Tree();
        var unresolved = Missing(first);
        var cycle = Missing(other, name: "Consumer");
        var generated = Missing(Tree());
        var calls = 0;
        IEnumerable<Diagnostic> Probe()
        {
            calls++;
            yield return unresolved;
        }

        var result = LocalMacroDiagnostics.RewriteDependencyCycles(
            [first, other], [unresolved, cycle, generated, Missing(first, 4)], Probe());
        Assert.Equal(1, calls);
        Assert.Same(unresolved, result[0]);
        Assert.Equal("RAVM003", result[1].Id);
        Assert.Same(cycle.Location, result[1].Location);
        Assert.Equal("Consumer", Assert.Single(result[1].GetMessageArgs()));
        Assert.Same(generated, result[2]);
        Assert.Equal("RAVM003", result[3].Id);
    }

    [Fact]
    public void EqualMessagesInDifferentFilesAndDistinctLocationsSurviveCombination()
    {
        var first = Tree();
        var other = Tree();
        var loweredFirst = Tree();
        var loweredOther = Tree();
        var authored = Missing(first);
        var elsewhere = Missing(loweredOther);
        var distinct = Missing(first, 3);
        var anotherName = Missing(loweredFirst, name: "another");
        var warning = new Diagnostic(authored.Descriptor, loweredFirst.GetLocation(authored.Location.SourceSpan),
            authored.GetMessageArgs(), DiagnosticSeverity.Warning);
        var result = LocalMacroDiagnostics.Combine([authored],
            [Missing(loweredFirst, 5), elsewhere, distinct, anotherName, warning, Missing(first)],
            [first, other], [loweredFirst, loweredOther]);
        Assert.Equal(5, result.Length);
        Assert.Same(authored, result[0]);
        Assert.Same(elsewhere, result[1]);
        Assert.Same(distinct, result[2]);
        Assert.Same(anotherName, result[3]);
        Assert.Same(warning, result[4]);
    }

    [Fact]
    public void EmptyAndDuplicateInputsReuseTheOriginalArrays()
    {
        var tree = Tree();
        ImmutableArray<Diagnostic> diagnostics = [Missing(tree)];
        Assert.True(diagnostics == LocalMacroDiagnostics.Combine(diagnostics, [], [], []));
        Assert.True(diagnostics == LocalMacroDiagnostics.Combine([], diagnostics, [], []));
        Assert.True(diagnostics == LocalMacroDiagnostics.Combine(diagnostics, diagnostics, [tree], [tree]));
        Assert.True(diagnostics == LocalMacroDiagnostics.RewriteDependencyCycles([tree], diagnostics, diagnostics));
    }
}
