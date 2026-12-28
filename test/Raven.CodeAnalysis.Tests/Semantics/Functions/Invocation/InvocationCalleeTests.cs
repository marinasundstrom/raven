using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class InvocationCalleeTests : CompilationTestBase
{
    [Theory]
    [InlineData("Require<string>()", "RAV0320")]
    [InlineData("Require<int, int>()", "RAV1501")]
    public void RebindingExplicitCall_PreservesSpecificFailure(string call, string diagnostic)
    {
        var (compilation, tree) = CreateCompilation($$"""
            func Require<T>() -> int where T: struct => 1
            func Run() -> int => {{call}}
            """);
        var syntax = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var parent = compilation.GetSemanticModel(tree).GetBinder(syntax);
        var binder = new BlockBinder(parent.ContainingSymbol!, parent);

        for (var attempt = 0; attempt < 2; attempt++)
        {
            var result = InvocationCalleeBinding.Bind(binder, syntax);
            Assert.Equal(BoundExpressionReason.OverloadResolutionFailed, result.Reason);
            var error = Assert.Single(binder.Diagnostics.AsEnumerable().Where(d => d.Severity == DiagnosticSeverity.Error));
            Assert.Equal(diagnostic, error.Id);
        }
    }
}
