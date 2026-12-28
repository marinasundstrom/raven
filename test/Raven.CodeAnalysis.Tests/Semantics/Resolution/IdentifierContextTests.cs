using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class IdentifierContextTests
{
    [Theory]
    [InlineData("let", true)]
    [InlineData("let", false)]
    [InlineData("var", true)]
    [InlineData("var", false)]
    public void EarlierDeclaratorOwnsNameBeforeLaterOuterLocal(string keyword, bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Run(flag: bool) -> int {
                    if flag {
                        {{keyword}} item = 41, next = item + 1
                        return next
                    }
                    let item = "outer"
                    return item.Length
                }
            }
            """);
        var compilation = Create(tree);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var use = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .First(n => n.Identifier.ValueText == "item");
        var local = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(use).Symbol);
        var first = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().First();
        Assert.Equal(first.Span, Assert.Single(local.DeclaringSyntaxReferences).GetSyntax().Span);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("let")]
    [InlineData("var")]
    public void LaterDeclaratorReportsUseBeforeDeclaration(string keyword)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Run() -> int {
                    {{keyword}} next = item + 1, item = 41
                    return next
                }
            }
            """);
        var use = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(n => n.Identifier.ValueText == "item");
        var diagnostic = Assert.Single(Create(tree).GetDiagnostics().Where(d => d.Id == "RAV0174"));
        Assert.Equal(use.Span, diagnostic.Location.SourceSpan);
    }

    private static Compilation Create(SyntaxTree tree) =>
        Compilation.Create("IdentifierContext", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
