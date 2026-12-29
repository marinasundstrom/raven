using System.Linq;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

using Shouldly;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class ControlFlowExpressionTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void UnresolvedCall_ReportsDiagnosticsAndRejectsEmit(bool queryFlowFirst)
    {
        var (compilation, tree) = CreateCompilation("func Main() { missing() }");
        if (queryFlowFirst)
        {
            var body = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
            Assert.True(compilation.GetSemanticModel(tree).AnalyzeControlFlow(body).EndPointIsReachable);
        }

        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0103");
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.False(result.Success);
        Assert.Contains(result.Diagnostics, diagnostic => diagnostic.Id == "RAV0103");
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ForwardGotoReachesLabelWithoutReopeningSkippedStatements(bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            func Compute() -> int {
                goto done
                let skipped = 1
            done:
                return 42
            }
            """);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var statements = block.Statements;
        var label = Assert.IsType<LabeledStatementSyntax>(statements[2]);
        var whole = model.AnalyzeControlFlow(block);
        Assert.Equal(statements[1].Span, Assert.Single(whole.UnreachableStatements).Span);
        Assert.Equal(label.Statement.Span, Assert.Single(whole.ReturnStatements).Span);
        Assert.Empty(whole.EntryPoints);
        Assert.Empty(whole.ExitPoints);

        var suffix = model.AnalyzeControlFlow(statements[1], label);
        Assert.False(suffix.StartPointIsReachable);
        Assert.Equal(label.Span, Assert.Single(suffix.EntryPoints).Span);
        Assert.Equal(label.Statement.Span, Assert.Single(suffix.ReturnStatements).Span);
        Assert.Equal(statements[0].Span, Assert.Single(model.AnalyzeControlFlow(statements[0]).ExitPoints).Span);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void ForwardGotoAfterReturnCannotReachLabelInRange()
    {
        var (compilation, tree) = CreateCompilation("""
            func Compute() -> int {
                return 1
                goto done
            done:
                return 42
            }
            """);
        var block = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single();
        var label = block.Statements[2];
        var flow = compilation.GetSemanticModel(tree).AnalyzeControlFlow(label, label);
        Assert.False(flow.StartPointIsReachable);
        Assert.Empty(flow.ReturnStatements);
        Assert.Equal(label.Span, Assert.Single(flow.UnreachableStatements).Span);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void StatementRangeStopsBeforeFollowingReturn(bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            func Compute() -> int {
                let first = 1
                let second = first + 1
                return second
            }
            """);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var statements = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single().Statements;
        var model = compilation.GetSemanticModel(tree);
        var flow = model.AnalyzeControlFlow(statements[0], statements[1]);
        Assert.True(flow.Succeeded);
        Assert.True(flow.StartPointIsReachable);
        Assert.True(flow.EndPointIsReachable);
        Assert.Empty(flow.ReturnStatements);

        var includingReturn = model.AnalyzeControlFlow(statements[1], statements[2]);
        Assert.False(includingReturn.EndPointIsReachable);
        Assert.Equal(statements[2].Span, Assert.Single(includingReturn.ReturnStatements).Span);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void StatementRangeIncludesLastStatementInBlockExpression()
    {
        var (compilation, tree) = CreateCompilation("""
            func Compute() -> int {
                let value = {
                    let first = 1
                    return first
                }
                return value
            }
            """);
        var statements = tree.GetRoot().DescendantNodes().OfType<BlockSyntax>().Single().Statements;
        var flow = compilation.GetSemanticModel(tree).AnalyzeControlFlow(statements[0], statements[1]);
        Assert.True(flow.Succeeded);
        Assert.False(flow.EndPointIsReachable);
        Assert.Equal(statements[1].Span, Assert.Single(flow.ReturnStatements).Span);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void StatementRangeAfterReturnPreservesUnreachableStart()
    {
        var (compilation, tree) = CreateCompilation("""
            func Compute() -> int {
                return 1
                let second = 2
                return second
            }
            """);
        var statements = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single().Statements;
        var flow = compilation.GetSemanticModel(tree).AnalyzeControlFlow(statements[1], statements[2]);
        Assert.True(flow.Succeeded);
        Assert.False(flow.StartPointIsReachable);
        Assert.False(flow.EndPointIsReachable);
        Assert.Empty(flow.ReturnStatements);
        Assert.Equal(new[] { statements[1].Span, statements[2].Span }, flow.UnreachableStatements.Select(s => s.Span));
    }

    [Theory]
    [InlineData("if flag { return 1 } else { return 2 }", false)]
    [InlineData("if let captured: int = value { return captured } else { return 2 }", false)]
    [InlineData("if flag { return 1 } else { _ = value }", true)]
    public void DiscardedConditionalInMatchArmPreservesReturnPaths(string conditional, bool reachable)
    {
        var source = $$"""
            func Compute(ch: char, flag: bool, value: int?) -> int {
                if flag {
                    match ch {
                        'a' => { {{conditional}} }
                        _ => { return 3 }
                    }
                } else {
                    return 4
                }
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        Assert.Equal(reachable, diagnostics.Any(d => d.Id == CompilerDiagnostics.NotAllCodePathsReturnAValue.Id));
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error && d.Id != CompilerDiagnostics.NotAllCodePathsReturnAValue.Id);
        var model = compilation.GetSemanticModel(tree);
        var body = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().First();
        var analysis = model.AnalyzeControlFlow(body);
        Assert.True(analysis.Succeeded);
        Assert.Equal(reachable, analysis.EndPointIsReachable);
    }

    [Fact]
    public void BreakExpressionInMatch_MakesInfiniteLoopEndpointReachable()
    {
        const string source = """
func Main() {
    loop {
        let value = 1
        let selected = match value {
            1 => break
            _ => value
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var loop = tree.GetRoot().DescendantNodes().OfType<LoopStatementSyntax>().Single();
        var analysis = model.AnalyzeControlFlow(loop);

        analysis.Succeeded.ShouldBeTrue();
        analysis.EndPointIsReachable.ShouldBeTrue();
    }

    [Fact]
    public void ContinueExpressionInMatch_DoesNotCompleteArmNormally()
    {
        const string source = """
func Main() {
    var count = 0
    loop {
        count += 1
        let selected = match count {
            1 => continue
            _ => break
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes()
            .OfType<LocalDeclarationStatementSyntax>()
            .Last();
        var analysis = model.AnalyzeControlFlow(declaration);

        analysis.Succeeded.ShouldBeTrue();
        analysis.EndPointIsReachable.ShouldBeFalse();
    }

    [Theory]
    [InlineData("break", OperationKind.BreakExpression)]
    [InlineData("continue", OperationKind.ContinueExpression)]
    public void GetOperation_LoopTransferExpression_ReturnsExpressionOperation(
        string expressionText,
        OperationKind expectedKind)
    {
        var source = $$"""
func Main() {
    loop {
        let value = match true {
            true => {{expressionText}}
            _ => ()
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        _ = compilation.GetDiagnostics();
        var expression = tree.GetRoot().DescendantNodes().OfType<ExpressionSyntax>()
            .Single(node => node.Kind is SyntaxKind.BreakExpression or SyntaxKind.ContinueExpression);

        var operation = model.GetOperation(expression);

        operation.ShouldNotBeNull();
        operation.Kind.ShouldBe(expectedKind);
        operation.Type.ShouldNotBeNull();
    }

    [Fact]
    public void GetOperation_YieldAndReturnExpressions_ReturnIteratorControlFlowOperations()
    {
        const string source = """
import System.Collections.Generic.*

func Items(stop: bool) -> IEnumerable<int> {
    match stop {
        false => yield 1
        _ => return
    }
    return
}
""";

        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        compilation.GetDiagnostics().ShouldBeEmpty();

        var yieldExpression = tree.GetRoot().DescendantNodes().OfType<YieldExpressionSyntax>().Single();
        var returnExpressions = tree.GetRoot().DescendantNodes().OfType<ReturnExpressionSyntax>().ToArray();

        model.GetOperation(yieldExpression)!.Kind.ShouldBe(OperationKind.YieldExpression);
        returnExpressions.ShouldNotBeEmpty();
        foreach (var returnExpression in returnExpressions)
            model.GetOperation(returnExpression)!.Kind.ShouldBe(OperationKind.ReturnExpression);
    }
}
