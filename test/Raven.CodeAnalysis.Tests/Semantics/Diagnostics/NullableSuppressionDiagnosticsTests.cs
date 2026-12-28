using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class NullableSuppressionDiagnosticsTests : DiagnosticTestBase
{
    [Theory]
    [InlineData("Optional<int>", "Optional")]
    [InlineData("Result<int, string>", "Result")]
    [Trait("Target", "DotNet")]
    public void DotNet_PostfixBang_SuppressesNullableBeforeExtractingPayload(string carrier, string name)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*

            class Probe {
                static func Read(input: {{carrier}}?) -> int {
                    let present = input!
                    return present!
                }
            }
            """);
        var compilation = Compilation.Create("NullableCarrier", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var bangs = tree.GetRoot().DescendantNodes().OfType<PostfixOperatorExpressionSyntax>().ToArray();
        Assert.Equal(2, bangs.Length);
        Assert.Equal(name, model.GetTypeInfo(bangs[0]).Type?.Name);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(bangs[1]).Type?.SpecialType);

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var warning = Assert.Single(diagnostics.Where(d => d.Id == CompilerDiagnostics.NullableSuppressionUsed.Id));
        Assert.Equal(bangs[0].Span, warning.Location.SourceSpan);
    }

    [Fact]
    public void NullableReferenceSuppression_ReportsWarning()
    {
        var code = """
func Foo(name: string?) -> int {
    let required = name!
    return required.Length
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics:
            [
                new DiagnosticResult(CompilerDiagnostics.NullableSuppressionUsed.Id)
                    .WithSpan(2, 20, 2, 25)
                    .WithSeverity(DiagnosticSeverity.Warning)
            ],
            disabledDiagnostics: ["RAV9012"]);

        verifier.Verify();
    }

    [Fact]
    public void NullableValueSuppression_ReportsWarning()
    {
        var code = """
func Foo(value: int?) -> int {
    let required = value!
    return required + 1
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics:
            [
                new DiagnosticResult(CompilerDiagnostics.NullableSuppressionUsed.Id)
                    .WithSpan(2, 20, 2, 26)
                    .WithSeverity(DiagnosticSeverity.Warning)
            ],
            disabledDiagnostics: ["RAV9012"]);

        verifier.Verify();
    }

    [Fact]
    public void NonNullableSuppression_DoesNotReportWarning()
    {
        var code = """
func Foo(value: string) -> int {
    let required = value!
    return required.Length
}
""";

        var verifier = CreateVerifier(code);

        verifier.Verify();
    }
}
