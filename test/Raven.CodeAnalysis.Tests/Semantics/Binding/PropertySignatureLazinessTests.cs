using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class PropertySignatureLazinessTests : CompilationTestBase
{
    [Theory]
    [InlineData("class C { val Value: int => missing }")]
    [InlineData("class C { val Value: int { get => missing } }")]
    [InlineData("class C { var Value: int { get => 1; set => missing = value } }")]
    [InlineData("class C { var Value: int { get => 1; init => missing = value } }")]
    [InlineData("record C { val Value: int => missing }")]
    [InlineData("record C { val Value: int { get => missing } }")]
    [InlineData("union U { case Empty\n val Computed: int => missing }")]
    [InlineData("union U { case Empty\n val Computed: int { get => missing } }")]
    [InlineData("union U { case Empty\n val self[index: int]: int { get => missing } }")]
    [InlineData("extension TextProperties for string { val Value: int => missing }")]
    [InlineData("extension TextProperties for string { val Value: int { get => missing } }")]
    [InlineData("class C { val self[index: int]: int => missing }")]
    [InlineData("class C { val self[index: int]: int { get => missing } }")]
    [InlineData("class C { var self[index: int]: int { get => index; set => missing = value } }")]
    public void DeclaringSignaturesDefersArrowBodiesButDiagnosticsStillBindThem(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var bodies = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().ToArray();
        Assert.NotEmpty(bodies);

        model.EnsureMemberSignaturesDeclared();

        foreach (var body in bodies)
        {
            Assert.Null(model.TryGetCachedBoundNode(body));
            Assert.Null(model.TryGetCachedBoundNode(body.Expression));
        }

        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(diagnostics, diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id &&
            diagnostic.GetMessage().Contains("'missing'", StringComparison.Ordinal));
        foreach (var body in bodies)
            Assert.NotNull(model.TryGetCachedBoundNode(body));
    }

    [Fact]
    public void OverloadedIndexerBodiesUseTheirOwnParametersAfterSignatureDeclaration()
    {
        var tree = SyntaxTree.ParseText("""
            class C {
                val self[index: int]: int { get => index }
                val self[index: string]: string { get => index }
            }
            """);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        model.EnsureMemberSignaturesDeclared();
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var bodies = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().ToArray();
        Assert.Equal(2, bodies.Length);
        SpecialType[] expected = [SpecialType.System_Int32, SpecialType.System_String];
        for (var i = 0; i < bodies.Length; i++)
        {
            var parameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(bodies[i].Expression).Symbol);
            Assert.Equal(expected[i], parameter.Type.SpecialType);
            Assert.Equal(expected[i], model.GetTypeInfo(bodies[i].Expression).Type!.SpecialType);
        }
    }

    [Fact]
    public void DocumentDiagnosticsBindDeferredIndexerAccessors()
    {
        var tree = SyntaxTree.ParseText("class C { val self[index: int]: int { get => missing } }");
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var body = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().Single();
        model.EnsureMemberSignaturesDeclared();
        Assert.Null(model.TryGetCachedBoundNode(body));

        Assert.Contains(model.GetDocumentDiagnostics(), diagnostic =>
            diagnostic.Id == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id);
        Assert.NotNull(model.TryGetCachedBoundNode(body));
    }
}
