using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class DiscardExpressionSemanticTests : DiagnosticTestBase
{
    [Fact]
    public void DiscardDeclarationAndAssignment_DoNotDeclareWritableLocal()
    {
        const string source = """
func Main() -> unit {
    let _ = 1
    _ = 2
}
""";

        var verifier = CreateVerifier(source);
        var result = verifier.GetResult();
        var tree = result.Compilation.SyntaxTrees.Single();
        var model = result.Compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var assignment = root.DescendantNodes().OfType<AssignmentStatementSyntax>().Single();

        Assert.Null(model.GetDeclaredSymbol(declarator));

        var analysis = model.AnalyzeDataFlow(assignment);
        Assert.True(analysis.Succeeded);
        Assert.Empty(analysis.WrittenInside);
        Assert.Empty(analysis.DataFlowsOut);

        verifier.Verify();
    }

    [Theory]
    [InlineData("let _: int[] = []")]
    [InlineData("val _: byte = 42")]
    public void AnnotatedDiscardAcceptsTheSameInitializerAsANamedLocal(string declaration)
    {
        var verifier = CreateVerifier("func Main() -> unit { " + declaration + " }");
        verifier.Verify();
    }

    [Fact]
    public void AnnotatedDiscardRejectsAnOutOfRangeConstant()
    {
        CreateVerifier("let _: byte = 256",
            [
                new DiagnosticResult(CompilerDiagnostics.CannotAssignFromTypeToType.Id).WithAnySpan().WithArguments("int", "byte"),
                new DiagnosticResult(CompilerDiagnostics.ExplicitConversionExists.Id).WithAnySpan().WithArguments("int", "byte")
            ]).Verify();
    }

    [Fact]
    public void MixedGroupLookupBeforeDiagnosticsFindsTheNamedLocalOnly()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                func Run() -> int {
                    let _ = 1, item = 2, _ = item
                    return item
                }
            }
            """);
        var compilation = Compilation.Create("MixedLookup", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);
        var nodes = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        var reference = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Last();
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(reference).Symbol);
        Assert.Null(model.GetDeclaredSymbol(nodes[0]));
        Assert.Same(local, model.GetDeclaredSymbol(nodes[1]));
        Assert.Null(model.GetDeclaredSymbol(nodes[2]));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        // Diagnostics can rebuild the body. Compare declaration identity across that boundary.
        var rebound = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(reference).Symbol);
        Assert.True(SymbolEqualityComparer.Default.Equals(local, rebound));
        Assert.Same(rebound, model.GetDeclaredSymbol(nodes[1]));
    }

    [Fact]
    public void DiscardExpression_ReportsDiagnostic()
    {
        const string source = "_ + 2";

        var verifier = CreateVerifier(
            source,
            [
                new DiagnosticResult(CompilerDiagnostics.DiscardExpressionNotAllowed.Id)
                    .WithSpan(1, 1, 1, 2)
            ]);

        verifier.Verify();
    }
}
