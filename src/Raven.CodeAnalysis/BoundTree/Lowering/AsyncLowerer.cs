using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class AsyncLowerer
{
    public static bool ContainsAwait(BoundNode node) => BoundAwaitAnalysis.ContainsAwait(node);

    public static BoundExpression RewriteAwaitlessLambdaBody(SourceLambdaSymbol lambda, BoundExpression body)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        // This rewrite is only valid for truly awaitless async lambdas.
        // If await is present, runtime-async expects value returns directly.
        if (ContainsAwait(body))
            return body;

        var compilation = GetCompilation(lambda);
        if (compilation.Options.UseHeapAsyncStateMachines)
            return body;

        return AwaitlessAsyncRewriter.RewriteLambdaBody(compilation, lambda.ReturnType, body);
    }

    public static BoundBlockStatement Rewrite(SourceMethodSymbol method, BoundBlockStatement body)
    {
        return RewriteMethod(method, body).Body;
    }

    public static AsyncRewriteResult RewriteMethod(SourceMethodSymbol method, BoundBlockStatement body)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        var compilation = GetCompilation(method);
        body = AwaitForLowerer.Rewrite(compilation, method, body);

        var analysis = AsyncMethodAnalysis.Analyze(compilation, method, body);
        if (analysis.ContainsAwait)
        {
            body = LowerBeforeAsyncRewrite(compilation, method, body);
            body = AsyncProtectedRegionLowerer.Rewrite(compilation, method, body);
            if (compilation.IsRuntimeAsyncEnabled)
                body = RuntimeAsyncLowerer.Rewrite(compilation, method, body);
        }

        return RewriteMethod(compilation, method, body, analysis);
    }

    public static AsyncRewriteResult Rewrite(
        SourceLambdaSymbol lambda,
        BoundBlockStatement body,
        SynthesizedAsyncStateMachineTypeSymbol? stateMachine = null,
        TypeSymbol? selfType = null)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        var compilation = GetCompilation(lambda);
        body = AwaitForLowerer.Rewrite(compilation, lambda, body);

        var analysis = AsyncMethodAnalysis.Analyze(compilation, lambda, body);
        if (analysis.ContainsAwait)
        {
            body = LowerBeforeAsyncRewrite(compilation, lambda, body);
            body = AsyncProtectedRegionLowerer.Rewrite(compilation, lambda, body);
            if (compilation.IsRuntimeAsyncEnabled)
                body = RuntimeAsyncLowerer.Rewrite(compilation, lambda, body);
        }

        if (!analysis.ContainsAwait && !compilation.IsRuntimeAsyncEnabled && !compilation.Options.UseHeapAsyncStateMachines)
            body = AwaitlessAsyncRewriter.RewriteBlock(compilation, lambda.ReturnType, body);

        if (!analysis.RequiresStateMachine)
            return new AsyncRewriteResult(body, stateMachine, analysis);

        stateMachine ??= lambda.AsyncStateMachine;
        if (stateMachine is null)
        {
            var receiver = AsyncReceiverAnalysis.Resolve(lambda, body, selfType);
            stateMachine = compilation.CreateAsyncStateMachine(lambda, receiver);
            lambda.SetAsyncStateMachine(stateMachine);
        }

        if (stateMachine.OriginalBody is null)
            stateMachine.SetOriginalBody(body);

        if (stateMachine.MoveNextBody is null)
        {
            var moveNextBody = CreateMoveNextBody(compilation, stateMachine);
            stateMachine.SetMoveNextBody(moveNextBody);
        }

        if (stateMachine.SetStateMachineBody is null)
        {
            var setStateMachineBody = AsyncKickoffLowering.SetStateMachineBody(stateMachine);
            if (setStateMachineBody is not null)
                stateMachine.SetSetStateMachineBody(setStateMachineBody);
        }

        var asyncMethod = stateMachine.AsyncMethod;
        var rewrittenBody = AsyncKickoffLowering.Rewrite(stateMachine, asyncMethod);
        return new AsyncRewriteResult(rewrittenBody, stateMachine, analysis);
    }

    private static BoundBlockStatement LowerBeforeAsyncRewrite(Compilation compilation, MethodSymbol owner, BoundBlockStatement body) =>
        new BodyPreparation(owner, compilation).Rewrite(body, compilation, compilation.IsRuntimeAsyncEnabled,
            useExceptionHandling: compilation.Options.RuntimeDisposalContract is not { UseExceptionHandling: false });

    private sealed class BodyPreparation(MethodSymbol owner, UseLoweringServices disposal) : AsyncBodyPreparation(owner, disposal)
    {
        protected override BoundStatement LowerStatement(BoundStatement statement) => Lowerer.LowerStatement(Owner, statement);
        protected override BoundExpression LowerExpression(BoundExpression expression) => Lowerer.LowerExpression(Owner, expression);
        protected override BoundBlockStatement LowerBlock(BoundBlockStatement block) => Lowerer.LowerBlock(Owner, block);
    }

    private static AsyncRewriteResult RewriteMethod(
        Compilation compilation,
        SourceMethodSymbol method,
        BoundBlockStatement body,
        AsyncMethodAnalysis analysis)
    {

        if (!analysis.ContainsAwait && !compilation.IsRuntimeAsyncEnabled && !compilation.Options.UseHeapAsyncStateMachines)
            body = AwaitlessAsyncRewriter.RewriteBlock(compilation, method.ReturnType, body);

        if (!analysis.RequiresStateMachine)
            return new AsyncRewriteResult(body, method.AsyncStateMachine, analysis);

        if (method.AsyncStateMachine is null)
        {
            var stateMachine = compilation.CreateAsyncStateMachine(method);
            method.SetAsyncStateMachine(stateMachine);
        }

        var asyncStateMachine = method.AsyncStateMachine;
        if (asyncStateMachine is null)
            throw new InvalidOperationException("Async state machine not created.");

        if (asyncStateMachine.OriginalBody is null)
            asyncStateMachine.SetOriginalBody(body);

        if (asyncStateMachine.MoveNextBody is null)
        {
            var moveNextBody = CreateMoveNextBody(compilation, asyncStateMachine);
            asyncStateMachine.SetMoveNextBody(moveNextBody);
        }

        if (asyncStateMachine.SetStateMachineBody is null)
        {
            var setStateMachineBody = AsyncKickoffLowering.SetStateMachineBody(asyncStateMachine);
            if (setStateMachineBody is not null)
                asyncStateMachine.SetSetStateMachineBody(setStateMachineBody);
        }

        var rewrittenBody = AsyncKickoffLowering.Rewrite(asyncStateMachine, method);
        return new AsyncRewriteResult(rewrittenBody, asyncStateMachine, analysis);
    }

    public static bool ShouldRewrite(SourceMethodSymbol method, BoundBlockStatement body)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        return method.IsAsync && !method.IsIterator && !method.IsSignatureSkeleton;
    }

    public static bool ShouldRewrite(SourceLambdaSymbol lambda, BoundBlockStatement body)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        return lambda.IsAsync && !lambda.IsIterator;
    }

    private static BoundBlockStatement CreateMoveNextBody(
        Compilation compilation,
        SynthesizedAsyncStateMachineTypeSymbol stateMachine) =>
        new AsyncMoveNextBody(stateMachine, stateMachine.GetBuilderMembers(stateMachine.AsyncMethod),
            compilation, compilation, compilation.Options.PropagateAsyncCancellation).Build(Lowerer.LowerBlock);

    internal readonly struct AsyncRewriteResult
    {
        public AsyncRewriteResult(
            BoundBlockStatement body,
            SynthesizedAsyncStateMachineTypeSymbol? stateMachine,
            AsyncMethodAnalysis analysis)
        {
            Body = body;
            StateMachine = stateMachine;
            Analysis = analysis;
        }

        public BoundBlockStatement Body { get; }

        public SynthesizedAsyncStateMachineTypeSymbol? StateMachine { get; }

        public AsyncMethodAnalysis Analysis { get; }
    }

    private static Compilation GetCompilation(Symbol symbol)
    {
        if (symbol?.ContainingAssembly is SourceAssemblySymbol sourceAssembly)
            return sourceAssembly.Compilation;

        throw new InvalidOperationException("Async lowering requires a source assembly symbol.");
    }
}
