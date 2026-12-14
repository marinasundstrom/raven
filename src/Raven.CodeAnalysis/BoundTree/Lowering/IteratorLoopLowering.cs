using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract class IteratorLoopLowering(
    BinaryOperatorServices operators, UseLoweringServices disposal, TypeInferenceServices conversions,
    SynthesizedIteratorTypeSymbol machine, MethodSymbol owner) : StateMachineLoopRewriter(operators)
{
    protected IteratorStateDispatch Dispatch { get; } = new(operators, owner, machine.StateField);
    protected IteratorLocalStorage Storage { get; } = new(machine, owner, disposal.UnitTypeSymbol);
    protected IteratorFinallyFrame? CurrentFinally { get; set; }

    public override bool CanExpand(BoundForStatement node) =>
        node.Iteration.Kind is ForIterationKind.Range or ForIterationKind.Array
            or ForIterationKind.Generic or ForIterationKind.NonGeneric;

    protected override LocalSymbol Temporary(string name, TypeSymbol type) => Storage.CreateTemp(name, type);
    protected override BoundExpression Read(LocalSymbol local) => Storage.Access(local);
    protected override BoundExpression ConvertValue(BoundExpression value, TypeSymbol type) =>
        IteratorHelperLowering.ConvertIfNeeded(conversions, value, type);
    protected override BoundStatement Initialize(LocalSymbol local, BoundExpression value) => Storage.Assign(local, value);
    protected override BoundStatement Assign(LocalSymbol local, BoundExpression value) => Storage.Assign(local, value);

    public override LabelSymbol CreateLoopLabel(string name) =>
        new LabelSymbolImplementation(name, owner, machine, machine.ContainingNamespace, [Location.None], []);

    protected override BoundStatement Enumeration(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var iteration = node.Iteration;
        var get = iteration.GetEnumeratorMethod!;
        var collection = VisitExpression(node.Collection) ?? node.Collection;
        var iterator = Temporary("forEnumerator", get.ReturnType);
        var acquire = Initialize(iterator, EnumeratorLowering.Acquire(get, collection));
        var receiver = Read(iterator);
        var condition = ConvertValue(EnumeratorLowering.Call(iteration.MoveNextMethod!, receiver),
            operators.GetSpecialType(SpecialType.System_Boolean));
        var current = EnumeratorLowering.Call(iteration.CurrentGetter!, receiver);
        var cleanup = EnumeratorLowering.Cleanup(disposal, receiver);
        var statements = new List<BoundStatement>(7);
        if (cleanup is null)
        {
            statements.Add(acquire);
            var body = VisitLoopBody(node.Body, end, next);
            return Finish(statements, node.Local, body, end, next, condition, current);
        }

        // Record only suspensions inside the loop. Failed acquisition owns no resource.
        var firstState = Dispatch.Count;
        var guarded = Dispatch.GuardFinally(cleanup);
        var outer = CurrentFinally;
        CurrentFinally = new IteratorFinallyFrame(outer) { FinallyBlock = guarded };
        BoundStatement rewritten;
        try
        {
            rewritten = VisitLoopBody(node.Body, end, next);
        }
        finally
        {
            CurrentFinally = outer;
        }

        var loop = Finish(statements, node.Local, rewritten, end, next, condition, current);
        var region = Dispatch.Protect(new BoundTryStatement(loop, [], guarded), firstState);
        return new BoundBlockStatement(ImmutableArray.Create(acquire, region));
    }
}
