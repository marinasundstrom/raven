using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

using Shouldly;

namespace Raven.CodeAnalysis.Tests.Semantics;

public class GlobalStatementDataFlowTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void StatementRange_TracksEntryAndExitInBothBlockForms(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            func Compute() -> int {
                let value = {
                    let before = 1
                    let inside = before
                    let after = inside
                    return after
                }
                return value
            }
            """);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);
        var inner = tree.GetRoot().DescendantNodes().OfType<BlockSyntax>().Single().Statements;
        var outer = tree.GetRoot().DescendantNodes().OfType<BlockStatementSyntax>().Single().Statements;
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var range = model.AnalyzeDataFlow(inner[1], inner[1]);
        range.Succeeded.ShouldBeTrue();
        range.VariablesDeclared.Select(s => s.Name).ShouldBe(new[] { "inside" });
        range.DefinitelyAssignedOnEntry.Select(s => s.Name).ShouldBe(new[] { "before" });
        range.DefinitelyAssignedOnExit.Select(s => s.Name).Order().ShouldBe(new[] { "before", "inside" });

        var pair = model.AnalyzeDataFlow(inner[1], inner[2]);
        pair.VariablesDeclared.Select(s => s.Name).Order().ShouldBe(new[] { "after", "inside" });
        pair.ReadInside.Select(s => s.Name).Order().ShouldBe(new[] { "before", "inside" });
        var initializer = inner[1].DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().Initializer!.Value;
        model.AnalyzeDataFlow(initializer).ReadInside.Single().Name.ShouldBe("before");

        var tail = model.AnalyzeDataFlow(outer[1], outer[1]);
        tail.Succeeded.ShouldBeTrue();
        tail.DefinitelyAssignedOnEntry.Select(s => s.Name).ShouldBe(new[] { "value" });
        model.AnalyzeDataFlow(inner[2], inner[1]).Succeeded.ShouldBeFalse();
        model.AnalyzeDataFlow(inner[1], outer[1]).Succeeded.ShouldBeFalse();
    }

    [Fact]
    public void GlobalForEach_AnalyzesAsImperativeLoop()
    {
        var code = """
import System.Console.*
let numbers = [1, 2, 3]
let total = 0
for number in numbers {
    total = total + number
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var forStatement = syntaxTree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var block = (BlockStatementSyntax)forStatement.Body;

        semanticModel.GetBoundNode(forStatement).ShouldBeOfType<BoundForStatement>();
        var totalDeclarator = syntaxTree.GetRoot().DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .Single(d => d.Identifier.ValueText == "total");

        semanticModel.GetDeclaredSymbol(totalDeclarator).ShouldNotBeNull();

        var analysis = semanticModel.AnalyzeDataFlow(block);

        analysis.Succeeded.ShouldBeTrue();
        analysis.DefinitelyAssignedOnEntry.Select(s => s.Name).ShouldContain("total");
    }
}
