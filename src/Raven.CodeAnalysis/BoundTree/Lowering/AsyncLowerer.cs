using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface AsyncLoweringServices : StateMachineServices
{
    AwaitForServices Loops { get; }
    AwaitlessAsyncServices Awaitless { get; }
    AsyncProtectedRegionServices Regions { get; }
    RuntimeAsyncServices Runtime { get; }
    UseLoweringServices Disposal { get; }
    bool PropagateCancellation { get; }
    Func<Symbol, BoundBlockStatement, BoundBlockStatement> LowerBlock { get; }
    AsyncBodyPreparation CreatePreparation(MethodSymbol owner);
    SynthesizedAsyncStateMachineTypeSymbol CreateMachine(MethodSymbol method, TypeSymbol? selfType);
}

internal static class AsyncLowerer
{
    internal readonly record struct AsyncRewriteResult(
        BoundBlockStatement Body, SynthesizedAsyncStateMachineTypeSymbol? StateMachine, AsyncMethodAnalysis Analysis);

    public static bool ContainsAwait(BoundNode node) => BoundAwaitAnalysis.ContainsAwait(node);

    public static BoundExpression RewriteAwaitlessLambdaBody(SourceLambdaSymbol lambda, BoundExpression body)
    {
        ArgumentNullException.ThrowIfNull(lambda);
        ArgumentNullException.ThrowIfNull(body);
        if (ContainsAwait(body))
            return body;

        var services = GetServices(lambda);
        return services.UseHeapAsyncStateMachines
            ? body
            : AwaitlessAsyncRewriter.RewriteLambdaBody(services.Awaitless, lambda.ReturnType, body);
    }

    public static BoundBlockStatement Rewrite(SourceMethodSymbol method, BoundBlockStatement body) =>
        RewriteMethod(method, body).Body;

    public static AsyncRewriteResult RewriteMethod(SourceMethodSymbol method, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(method);
        ArgumentNullException.ThrowIfNull(body);
        return RewriteMethod(GetServices(method), method, body);
    }

    internal static AsyncRewriteResult RewriteMethod(AsyncLoweringServices services, SourceMethodSymbol method, BoundBlockStatement body)
    {
        body = AwaitForLowerer.Rewrite(services.Loops, method, body);
        var analysis = AsyncMethodAnalysis.Analyze(services, method, body);
        body = Prepare(services, method, body, analysis);
        var machine = method.AsyncStateMachine;
        if (!analysis.RequiresStateMachine)
            return new(body, machine, analysis);

        if (machine is null)
        {
            machine = services.CreateMachine(method, null);
            method.SetAsyncStateMachine(machine);
        }

        // Rebinding can supply a new method with different parameter symbols.
        return Finish(services, machine, method, body, analysis);
    }

    public static AsyncRewriteResult Rewrite(SourceLambdaSymbol lambda, BoundBlockStatement body,
        SynthesizedAsyncStateMachineTypeSymbol? stateMachine = null, TypeSymbol? selfType = null)
    {
        ArgumentNullException.ThrowIfNull(lambda);
        ArgumentNullException.ThrowIfNull(body);
        return Rewrite(GetServices(lambda), lambda, body, stateMachine, selfType);
    }

    internal static AsyncRewriteResult Rewrite(AsyncLoweringServices services, SourceLambdaSymbol lambda,
        BoundBlockStatement body, SynthesizedAsyncStateMachineTypeSymbol? stateMachine = null, TypeSymbol? selfType = null)
    {
        body = AwaitForLowerer.Rewrite(services.Loops, lambda, body);
        var analysis = AsyncMethodAnalysis.Analyze(services, lambda, body);
        body = Prepare(services, lambda, body, analysis);
        if (!analysis.RequiresStateMachine)
            return new(body, stateMachine, analysis);

        stateMachine ??= lambda.AsyncStateMachine;
        if (stateMachine is null)
        {
            stateMachine = services.CreateMachine(lambda, AsyncReceiverAnalysis.Resolve(lambda, body, selfType));
            lambda.SetAsyncStateMachine(stateMachine);
        }

        return Finish(services, stateMachine, stateMachine.AsyncMethod, body, analysis);
    }

    private static BoundBlockStatement Prepare(AsyncLoweringServices services, MethodSymbol owner,
        BoundBlockStatement body, AsyncMethodAnalysis analysis)
    {
        var runtime = services.IsRuntimeAsyncEnabled;
        if (!analysis.ContainsAwait)
            return runtime || services.UseHeapAsyncStateMachines
                ? body
                : AwaitlessAsyncRewriter.RewriteBlock(services.Awaitless, owner.ReturnType, body);

        var regions = services.Regions;
        body = services.CreatePreparation(owner).Rewrite(body, regions, runtime,
            useExceptionHandling: services.Disposal.DisposalContract is not { UseExceptionHandling: false });
        body = AsyncProtectedRegionLowerer.Rewrite(regions, owner, body);
        return runtime ? RuntimeAsyncLowerer.Rewrite(services.Runtime, owner, body) : body;
    }

    private static AsyncRewriteResult Finish(AsyncLoweringServices services, SynthesizedAsyncStateMachineTypeSymbol machine,
        MethodSymbol method, BoundBlockStatement body, AsyncMethodAnalysis analysis)
    {
        if (machine.OriginalBody is null)
            machine.SetOriginalBody(body);

        if (machine.MoveNextBody is null)
        {
            var builder = new AsyncMoveNextBody(machine, machine.GetBuilderMembers(machine.AsyncMethod),
                services.Regions, services.Disposal, services.PropagateCancellation);
            machine.SetMoveNextBody(builder.Build(services.LowerBlock));
        }

        if (machine.SetStateMachineBody is null && AsyncKickoffLowering.SetStateMachineBody(machine) is { } registration)
            machine.SetSetStateMachineBody(registration);

        return new(AsyncKickoffLowering.Rewrite(machine, method), machine, analysis);
    }

    public static bool ShouldRewrite(SourceMethodSymbol method, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(method);
        ArgumentNullException.ThrowIfNull(body);
        return method.IsAsync && !method.IsIterator && !method.IsSignatureSkeleton;
    }

    public static bool ShouldRewrite(SourceLambdaSymbol lambda, BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(lambda);
        ArgumentNullException.ThrowIfNull(body);
        return lambda.IsAsync && !lambda.IsIterator;
    }

    private static AsyncLoweringServices GetServices(MethodSymbol method)
    {
        if (method.ContainingAssembly is SourceAssemblySymbol { Services: AsyncLoweringServices services })
            return services;

        throw new InvalidOperationException("Async lowering requires a source assembly symbol.");
    }
}
