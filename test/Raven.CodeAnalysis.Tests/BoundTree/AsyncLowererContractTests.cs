using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncLowererContractTests
{
    [Theory]
    [InlineData(false, false, true)]
    [InlineData(true, false, true)]
    [InlineData(false, true, true)]
    [InlineData(true, true, true)]
    [InlineData(false, true, false)]
    [InlineData(true, true, false)]
    public void RewritingReusesOneMachineAndItsPreparedBody(bool lambda, bool heap, bool awaits)
    {
        var (seed, builder, awaitValue) = AsyncSuspensionLoweringTests.Create(heap, false, false);
        var types = seed.Services;
        var method = Assert.IsType<SourceMethodSymbol>(seed.AsyncMethod);
        var closure = types.GetSpecialType(SpecialType.System_Object);
        var function = new SourceLambdaSymbol([], method.ReturnType, method, isAsync: true);
        var services = Services(heap, runtime: false);
        var regions = Make<AsyncProtectedRegionServices>(SymbolKind.Namespace, "Regions");
        var disposal = new UseDisposalContractTests.Services();
        Set(types.GetSpecialType(SpecialType.System_Void), "get_IsValueType", true);
        Set(method.ReturnType, "get_EnumUnderlyingType", null);
        Set(regions, "GetSpecialType", ((IdentityProxy)types).Values["GetSpecialType"]);
        Set(services, "get_Regions", regions);
        Set(services, "get_Disposal", disposal);
        Set(services, "get_PropagateCancellation", false);
        Set(services, "CreatePreparation", (Func<object?[]?, object?>)(args => new Preparation((MethodSymbol)args![0]!, disposal)));
        Set(builder.BuilderField.Type, "GetMembers", (Func<object?[]?, object?>)(args =>
            args?.FirstOrDefault() is "AwaitOnCompleted"
                ? ImmutableArray.Create<Symbol>(builder.AwaitOnCompleted!)
                : ImmutableArray<Symbol>.Empty));
        var creations = 0;
        Set(services, "CreateMachine", (Func<object?[]?, object?>)(args =>
        {
            creations++;
            Assert.Same(lambda ? (MethodSymbol)function : method, args![0]);
            Assert.Same(lambda ? closure : null, args[1]);
            return new SynthesizedAsyncStateMachineTypeSymbol(types, (MethodSymbol)args[0]!, "State", (TypeSymbol?)args[1]);
        }));
        var lowered = 0;
        Set(services, "get_LowerBlock", (Func<Symbol, BoundBlockStatement, BoundBlockStatement>)((owner, block) =>
        {
            Assert.Equal("MoveNext", owner.Name);
            Assert.False(BoundAwaitAnalysis.ContainsAwait(block));
            lowered++;
            return block;
        }));

        var body = new BoundBlockStatement([new BoundReturnStatement(awaits ? awaitValue(method.ReturnType)
            : new BoundDefaultValueExpression(method.ReturnType))]);
        var first = Rewrite();
        var machine = Assert.IsType<SynthesizedAsyncStateMachineTypeSymbol>(first.StateMachine);
        Assert.Equal(new AsyncMethodAnalysis(true, awaits), first.Analysis);
        Assert.Same(machine, lambda ? function.AsyncStateMachine : method.AsyncStateMachine);
        Assert.Equal(awaits, BoundAwaitAnalysis.ContainsAwait(machine.OriginalBody!));
        Assert.False(BoundAwaitAnalysis.ContainsAwait(first.Body));
        var moveNext = machine.MoveNextBody;
        Assert.NotNull(moveNext);
        var second = Rewrite();
        Assert.Same(machine, second.StateMachine);
        Assert.Same(moveNext, machine.MoveNextBody);
        Assert.Equal(1, creations);
        Assert.Equal(1, lowered);

        AsyncLowerer.AsyncRewriteResult Rewrite() => lambda
            ? AsyncLowerer.Rewrite(services, function, body, selfType: closure)
            : AsyncLowerer.RewriteMethod(services, method, body);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RuntimeAsyncSkipsMachineCreationForAwaitlessCallables(bool heap)
    {
        var (seed, _, _) = AsyncSuspensionLoweringTests.Create(heap, false, false);
        var method = Assert.IsType<SourceMethodSymbol>(seed.AsyncMethod);
        var lambda = new SourceLambdaSymbol([], method.ReturnType, method, isAsync: true);
        var services = Services(heap, runtime: true);
        var body = new BoundBlockStatement([]);
        Assert.True(AsyncLowerer.ShouldRewrite(method, body));
        Assert.True(AsyncLowerer.ShouldRewrite(lambda, body));
        var result = AsyncLowerer.RewriteMethod(services, method, body);
        Assert.Null(result.StateMachine);
        Assert.False(result.Analysis.RequiresStateMachine);
        Assert.Same(body, result.Body);
        Assert.Same(seed, AsyncLowerer.Rewrite(services, lambda, body, seed).StateMachine);
        Assert.Null(lambda.AsyncStateMachine);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void RuntimeAsyncSelectsTheAwaiterProtocolWithoutCreatingAMachine(bool lambda, bool direct)
    {
        var runtime = new RuntimeAsyncContractTests.Services();
        var services = Services(heap: false, runtime: true);
        var disposal = new UseDisposalContractTests.Services();
        Set(services, "get_Runtime", runtime);
        Set(services, "get_Disposal", disposal);
        Set(services, "get_Regions", Make<AsyncProtectedRegionServices>(SymbolKind.Namespace, "Regions"));
        Set(services, "CreatePreparation", (Func<object?[]?, object?>)(args => new Preparation((MethodSymbol)args![0]!, disposal)));
        var input = direct ? runtime.GetSpecialType(SpecialType.System_Threading_Tasks_Task) : Named("App", "Custom");
        Set(input, "get_IsNullable", false);
        var awaitable = runtime.Await(input, "Awaiter", critical: true);
        var method = new SourceMethodSymbol("Run", awaitable.ResultType, [], input, input, null, [], [], isAsync: true);
        var body = new BoundBlockStatement([new BoundReturnStatement(awaitable)]);
        var result = lambda
            ? AsyncLowerer.Rewrite(services, new SourceLambdaSymbol([], method.ReturnType, method, isAsync: true), body)
            : AsyncLowerer.RewriteMethod(services, method, body);

        Assert.Equal(new AsyncMethodAnalysis(false, true), result.Analysis);
        Assert.Null(result.StateMachine);
        Assert.Equal(direct ? 0 : 1, runtime.Lookups);
        if (!direct)
            Assert.Equal("UnsafeAwaitAwaiter:Awaiter", Assert.Single(runtime.Constructions));
    }

    private static AsyncLoweringServices Services(bool heap, bool runtime)
    {
        var services = Make<AsyncLoweringServices>(SymbolKind.Namespace, "Async");
        Set(services, "get_UseHeapAsyncStateMachines", heap);
        Set(services, "get_IsRuntimeAsyncEnabled", runtime);
        Set(services, "get_Loops", Make<AwaitForServices>(SymbolKind.Namespace, "Loops"));
        return services;
    }

    private sealed class Preparation(MethodSymbol owner, UseLoweringServices disposal) : AsyncBodyPreparation(owner, disposal)
    {
        protected override BoundBlockStatement LowerBlock(BoundBlockStatement block) => block;
        protected override BoundStatement LowerStatement(BoundStatement statement) => statement;
        protected override BoundExpression LowerExpression(BoundExpression expression) => expression;
    }
}
