using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class ImplicitMemberTests : CompilationTestBase
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void QualifiedCasePatternDoesNotRequireThePayloadOfAStandaloneValue(bool queryFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            union Choice {
                case Some(value: int)
                case None
            }

            func HasValue(input: Choice) -> bool => match input {
                Choice.Some => true
                Choice.None => false
            }

            func Make() -> Choice => Choice.Some
            """);
        var names = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>()
            .Where(name => name.Name.Identifier.ValueText == "Some").ToArray();
        Assert.Equal(2, names.Length);
        if (queryFirst)
            _ = compilation.GetSemanticModel(tree).GetTypeInfo(names[0]);

        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV1501", error.Id);
        Assert.Equal(names[1].Span, error.Location.SourceSpan);
    }

    [Theory]
    [InlineData(".Some", false)]
    [InlineData(".Some", true)]
    [InlineData("Choice.Some", false)]
    [InlineData("Choice.Some", true)]
    public void BareCaseWithRequiredPayload_ReportsAtValue(string expression, bool queryFirst)
    {
        var (compilation, tree) = CreateCompilation($$"""
            union Choice {
                case Some(value: int)
                case None
            }

            func Make() -> Choice => {{expression}}
            """);
        var value = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().Single().Expression;
        if (queryFirst)
            _ = compilation.GetSemanticModel(tree).GetTypeInfo(value);

        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV1501", error.Id);
        Assert.Equal(value.Span, error.Location.SourceSpan);
    }

    [Theory]
    [InlineData(".Done")]
    [InlineData("Choice.Done")]
    [InlineData(".Done(())")]
    [InlineData(".Some(42)")]
    [InlineData(".None")]
    public void CaseValue_BindsCompleteConstructor(string expression)
    {
        var (compilation, tree) = CreateCompilation($$"""
            union Choice {
                case Done(value: unit)
                case Some(value: int)
                case None
            }

            func Make() -> Choice => {{expression}}
            """);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var syntax = tree.GetRoot().DescendantNodes().OfType<ArrowExpressionClauseSyntax>().Single().Expression;
        var value = Assert.IsType<BoundUnionCaseExpression>(compilation.GetSemanticModel(tree).GetBoundNode(syntax));
        Assert.Equal("Choice", value.UnionType.Name);
        var constructor = Assert.IsAssignableFrom<MethodSymbol>(value.CaseConstructor);
        Assert.Equal(constructor.Parameters.Length, value.Arguments.Length);
        if (expression.EndsWith(".Done", StringComparison.Ordinal))
            Assert.IsType<BoundUnitExpression>(Assert.Single(value.Arguments));
    }

    [Theory]
    [InlineData("string", "RAV0320")]
    [InlineData("string, string", "RAV1501")]
    public void GenericMember_ResolutionFailureStopsBeforeArgumentConversion(string types, string diagnostic)
    {
        var (compilation, _) = CreateCompilation($$"""
            class Box {
                static func Make<T>(value: T) -> Box where T: struct => Box()
            }
            let result: Box = .Make<{{types}}>("abc")
            """);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(diagnostic, error.Id);
    }
}
