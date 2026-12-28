using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class IndexerDiagnosticsTests : DiagnosticTestBase
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("", "'bool'")]
    [InlineData("val self[key: string]: int => 1", "'string'; 'bool'")]
    [InlineData("val self[key: bool]: int => 1", "'bool'")]
    [InlineData("private val self[key: string]: int => 1", "'bool'")]
    [InlineData("val self[x: int, y: int]: int => 1", "('int', 'int'); 'bool'")]
    public void MismatchedReadListsVisibleInstanceAndExtensionSignaturesOnce(string member, string expected)
    {
        var source = $$"""
            class Box { {{member}} }
            extension Access for Box { val self[index: bool]: int => 2 }
            func Main() { let x = Box()[0] }
            """;
        CreateVerifier(source, [
            new DiagnosticResult("RAV0022").WithAnySpan().WithArguments("Box", "int", expected)
        ]).Verify();
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("let value = items[index, 0]")]
    [InlineData("items[index, 0] = 2")]
    [InlineData("items[index, 0] += 2")]
    [InlineData("let value = items[^1, 0]")]
    public void MatrixRejectsStoredAndInlineIndex(string statement)
    {
        var source = $$"""
            func Main() {}

            func test(items: int[,], index: System.Index) {
                {{statement}}
            }
            """;
        var errors = CreateVerifier(source).GetResult().Compilation.GetDiagnostics()
            .Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal("RAV0021", Assert.Single(errors).Id);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("int[]", "let value = items[0, 1]")]
    [InlineData("int[]", "items[0, 1] = 2")]
    [InlineData("int[]", "items[0, 1] += 2")]
    [InlineData("int[,]", "let value = items[0]")]
    [InlineData("int[,]", "items[0] = 2")]
    [InlineData("int[,]", "items[0] += 2")]
    public void ArrayRankMismatchReportsOneIndexingError(string type, string statement)
    {
        var source = $$"""
            func Main() {}

            func test(items: {{type}}) {
                {{statement}}
            }
            """;
        var errors = CreateVerifier(source).GetResult().Compilation.GetDiagnostics()
            .Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal("RAV0021", Assert.Single(errors).Id);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("int[]", "0")]
    [InlineData("int[,]", "0, 1")]
    public void MatchingRankAllowsReadsAndWrites(string type, string indices)
    {
        var source = $$"""
            func Main() {}

            func test(items: {{type}}) {
                let value = items[{{indices}}]
                items[{{indices}}] = value
                items[{{indices}}] += value
            }
            """;
        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ElementAccess_WithMismatchedIndexerArgument_ReportsNoMatchingIndexer()
    {
        var code = """
import System.Collections.Generic.*

record JsonObject(Properties: IDictionary<string, int>)

func Main() {
    let x = JsonObject(["name": 1])
    let y = x.Properties[0]
}
""";

        var verifier = CreateVerifier(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult("RAV0022")
                    .WithAnySpan()
                    .WithArguments("IDictionary<string, int>", "int", "'string'")
            ]);

        var result = verifier.GetResult();
        verifier.Verify();

        var diagnostic = Assert.Single(result.MatchedDiagnostics);
        Assert.Equal(
            "No indexer on 'IDictionary<string, int>' accepts argument type(s) 'int'. Available indexer parameter type(s): 'string'.",
            diagnostic.GetMessage());
    }
}
