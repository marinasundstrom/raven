using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class MethodCandidateTests : CompilationTestBase
{
    [Theory]
    [InlineData(".Make<string>", false)]
    [InlineData(".Make<string>", true)]
    [InlineData("Box.Make<string>", false)]
    [InlineData("Box.Make<string>", true)]
    public void PartialCall_InfersLeadingType(string callee, bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation($$"""
            class Box {
                static func Make<T, U>(value: T, tag: U) -> Box => Box()
            }
            let box: Box = {{callee}}(21, "a")
            """);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Single(invocation => invocation.ArgumentList.Arguments.Count == 2);
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.Equal([SpecialType.System_Int32, SpecialType.System_String], method.TypeArguments.Select(t => t.SpecialType));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExplicitCall_RejectedConstraintDoesNotLeak(bool reverse)
    {
        const string rejected = "func Choose<T>(value: T) -> int where T: struct => 1";
        const string applicable = "func Choose<T>(value: T, tag: int) -> int => tag";
        var (compilation, tree) = CreateCompilation($$"""
            {{(reverse ? applicable : rejected)}}
            {{(reverse ? rejected : applicable)}}
            let result = Choose<string>("abc", 42)
            """);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.Equal(2, method.Parameters.Length);
        Assert.Equal(SpecialType.System_String, Assert.Single(method.TypeArguments).SpecialType);
    }

    [Fact]
    public void ExplicitCall_AllConstraintsFail_ReportsAtTypeArgument()
    {
        var (compilation, tree) = CreateCompilation("""
            func Choose<T>(value: T) -> int where T: struct => 1
            func Choose<T>(value: T, tag: int) -> int where T: struct => tag
            let result = Choose<string>("abc", 42)
            """);
        var argument = tree.GetRoot().DescendantNodes().OfType<GenericNameSyntax>().Single().TypeArgumentList.Arguments[0];
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        Assert.NotEmpty(errors);
        Assert.All(errors, error =>
        {
            Assert.Equal("RAV0320", error.Id);
            Assert.Equal(argument.Span, error.Location.SourceSpan);
        });
    }
}
