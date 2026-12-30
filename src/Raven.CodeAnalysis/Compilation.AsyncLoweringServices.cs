using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : AsyncLoweringServices
{
    AwaitForServices AsyncLoweringServices.Loops => this;
    AwaitlessAsyncServices AsyncLoweringServices.Awaitless => this;
    AsyncProtectedRegionServices AsyncLoweringServices.Regions => this;
    RuntimeAsyncServices AsyncLoweringServices.Runtime => this;
    UseLoweringServices AsyncLoweringServices.Disposal => this;
    bool AsyncLoweringServices.PropagateCancellation => Options.PropagateAsyncCancellation;
    Func<Symbol, BoundBlockStatement, BoundBlockStatement> AsyncLoweringServices.LowerBlock => Lowerer.LowerBlock;

    SynthesizedAsyncStateMachineTypeSymbol AsyncLoweringServices.CreateMachine(MethodSymbol method, TypeSymbol? selfType) =>
        CreateAsyncStateMachine(method, selfType);

    AsyncBodyPreparation AsyncLoweringServices.CreatePreparation(MethodSymbol owner) =>
        new AsyncPreparation(owner, this);

    private sealed class AsyncPreparation(MethodSymbol owner, UseLoweringServices disposal) : AsyncBodyPreparation(owner, disposal)
    {
        protected override BoundStatement LowerStatement(BoundStatement statement) => Lowerer.LowerStatement(Owner, statement);
        protected override BoundExpression LowerExpression(BoundExpression expression) => Lowerer.LowerExpression(Owner, expression);
        protected override BoundBlockStatement LowerBlock(BoundBlockStatement block) => Lowerer.LowerBlock(Owner, block);
    }
}
