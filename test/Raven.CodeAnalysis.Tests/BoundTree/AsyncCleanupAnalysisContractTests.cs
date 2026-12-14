using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncCleanupAnalysisContractTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void SeparatesCompletionFromDeclarationLowering(bool hasFinally, bool hasUsing)
    {
        var declaration = new BoundLocalDeclarationStatement([], isUsing: hasUsing);
        var body = new BoundBlockStatement([declaration]);
        var region = new BoundTryStatement(body, [], hasFinally ? new BoundBlockStatement([]) : null);
        var analysis = AsyncCleanupAnalysis.Inspect(new BoundBlockStatement([region]));
        Assert.Equal(hasUsing, analysis.HasUsingDeclaration);
        Assert.Equal(hasUsing || hasFinally, analysis.DeferCompletion);
    }

    [Fact]
    public void NestedCallableOwnsItsCleanup()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var type = Named("Core", "Result");
        var region = new BoundTryStatement(new BoundBlockStatement([]), [], new BoundBlockStatement([]));
        var expression = new BoundBlockExpression([region], type);
        var lambda = new BoundFunctionExpression([], type, expression, method, type, [], []);
        var nested = new BoundBlockStatement([new BoundExpressionStatement(lambda)]);
        Assert.False(AsyncCleanupAnalysis.Inspect(nested).DeferCompletion);
        var direct = new BoundBlockStatement([new BoundExpressionStatement(expression)]);
        Assert.True(AsyncCleanupAnalysis.Inspect(direct).DeferCompletion);
    }
}
