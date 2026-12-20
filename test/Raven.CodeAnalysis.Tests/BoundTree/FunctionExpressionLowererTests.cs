using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class FunctionExpressionLowererTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnchangedBodyKeepsLambdaIdentity(bool block)
    {
        var type = Named("Core", "Result");
        var owner = Named("App", "Owner");
        var symbol = new SourceLambdaSymbol([], type, owner);
        BoundExpression body = block
            ? new BoundBlockExpression([], type)
            : new BoundDefaultValueExpression(type);
        var node = new BoundFunctionExpression([], type, body, symbol, type, [], []);

        var result = FunctionExpressionLowerer.Rewrite(node, owner,
            (actual, input) =>
            {
                Assert.True(block);
                Assert.Same(symbol, actual);
                return input;
            },
            (actual, input) =>
            {
                Assert.False(block);
                Assert.Same(symbol, actual);
                Assert.Same(body, input);
                return input;
            });
        Assert.Same(node, result);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void RewrittenBlockPreservesScopeDisposalAndReplay(bool originalScope, bool loweredScope)
    {
        var type = Named("Core", "Result");
        var owner = Named("App", "Owner");
        var symbol = new SourceLambdaSymbol([], type, owner);
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var body = new BoundBlockExpression([], type, [local], originalScope);
        var node = new BoundFunctionExpression([], type, body, symbol, type, [owner], [type]);
        var syntax = SyntaxTree.ParseText("let f = () => 1").GetRoot().DescendantNodes()
            .OfType<FunctionExpressionSyntax>().Single();
        var replay = new BoundUnboundFunctionExpression(symbol, syntax, [], [], []);
        node.AttachUnbound(replay);
        var replacement = Make<LocalSymbol>(SymbolKind.Local, "lowered");

        var result = FunctionExpressionLowerer.Rewrite(node, owner,
            (actual, input) =>
            {
                Assert.Same(symbol, actual);
                Assert.Equal(originalScope, input.IntroduceILScope);
                Assert.Same(local, Assert.Single(input.LocalsToDispose));
                return new BoundBlockStatement(input.Statements, [replacement], loweredScope);
            },
            (_, _) => throw new InvalidOperationException());

        var lowered = Assert.IsType<BoundBlockExpression>(result.Body);
        Assert.Equal(loweredScope, lowered.IntroduceILScope);
        Assert.Same(replacement, Assert.Single(lowered.LocalsToDispose));
        Assert.Same(type, lowered.UnitType);
        Assert.Same(symbol, result.Symbol);
        Assert.Same(replay, result.Unbound);
        Assert.Same(node.CapturedVariables, result.CapturedVariables);
        Assert.True(node.CandidateDelegates == result.CandidateDelegates);
        Assert.Same(body, node.Body);
    }
}
