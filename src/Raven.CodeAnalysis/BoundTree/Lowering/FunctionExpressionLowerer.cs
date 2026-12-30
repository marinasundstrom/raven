using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class FunctionExpressionLowerer
{
    public static BoundFunctionExpression Rewrite(BoundFunctionExpression lambda, Symbol containingSymbol)
        => Rewrite(lambda, containingSymbol, Lowerer.LowerBlock, Lowerer.LowerExpression);

    internal static BoundFunctionExpression Rewrite(
        BoundFunctionExpression lambda,
        Symbol containingSymbol,
        Func<Symbol, BoundBlockStatement, BoundBlockStatement> lowerBlock,
        Func<Symbol, BoundExpression, BoundExpression> lowerExpression)
    {
        var owner = lambda.Symbol ?? containingSymbol;

        var body = lambda.Body;

        if (lambda.Symbol is SourceLambdaSymbol { IsAsync: true, ContainsAwait: false } asyncLambda)
            body = AsyncLowerer.RewriteAwaitlessLambdaBody(asyncLambda, body);

        BoundExpression loweredBody;
        if (body is BoundBlockExpression block)
        {
            var input = new BoundBlockStatement(block.Statements, block.LocalsToDispose, block.IntroduceILScope);
            var result = lowerBlock(owner, input);
            loweredBody = ReferenceEquals(input, result)
                ? block
                : new BoundBlockExpression(result.Statements, block.UnitType, result.LocalsToDispose, result.IntroduceILScope);
        }
        else
        {
            loweredBody = lowerExpression(owner, body);
        }

        if (ReferenceEquals(loweredBody, lambda.Body))
            return lambda;

        var lowered = new BoundFunctionExpression(
            lambda.Parameters,
            lambda.ReturnType,
            loweredBody,
            owner,
            lambda.DelegateType,
            lambda.CapturedVariables,
            lambda.CandidateDelegates);

        if (lambda.Unbound is { } unbound)
            lowered.AttachUnbound(unbound);

        return lowered;
    }
}
