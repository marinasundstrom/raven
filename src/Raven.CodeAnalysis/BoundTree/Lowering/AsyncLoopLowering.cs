using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface AsyncLoopLoweringServices
{
    LocalSymbol Temporary(string name, TypeSymbol type);
    LabelSymbol Label(string name);
    BoundExpression Convert(BoundExpression value, TypeSymbol type);
}

// Expose synchronous iteration state before async capture analysis. IL-only loop
// temporaries cannot survive a MoveNext return. Cleanup must respect suspension.
internal sealed class AsyncLoopLowering : StateMachineLoopRewriter
{
    private readonly AsyncLoopLoweringServices services;
    private readonly UseLoweringServices disposal;
    private readonly bool useExceptionHandling;

    internal AsyncLoopLowering(AsyncLoopLoweringServices services, BinaryOperatorServices operators,
        UseLoweringServices disposal, bool useExceptionHandling) : base(operators)
    {
        this.services = services;
        this.disposal = disposal;
        this.useExceptionHandling = useExceptionHandling;
    }

    public override LabelSymbol CreateLoopLabel(string prefix) => services.Label(prefix);

    public override bool CanExpand(BoundForStatement node) => node.Iteration switch
    {
        { Kind: ForIterationKind.Array, ArrayType: not null } => true,
        { Kind: ForIterationKind.Range, RangeStart: not null, RangeEnd: not null, RangeStep: not null } => true,
        {
            Kind: ForIterationKind.Generic or ForIterationKind.NonGeneric, GetEnumeratorMethod: { } get,
            MoveNextMethod: not null, CurrentGetter: not null
        } => get.Parameters.Length == (get.IsExtensionMethod ? 1 : 0),
        _ => false
    };

    private static BoundStatement Declare(LocalSymbol local, BoundExpression value, bool dispose = false)
        => new BoundLocalDeclarationStatement(ImmutableArray.Create(new BoundVariableDeclarator(local, value)), dispose);

    protected override LocalSymbol Temporary(string name, TypeSymbol type) => services.Temporary(name, type);
    protected override BoundExpression Read(LocalSymbol local) => new BoundLocalAccess(local);
    protected override BoundExpression ConvertValue(BoundExpression value, TypeSymbol type) => services.Convert(value, type);
    protected override BoundStatement Initialize(LocalSymbol local, BoundExpression value) => Declare(local, value);
    protected override BoundStatement Assign(LocalSymbol local, BoundExpression value) =>
        new BoundAssignmentStatement(new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, disposal.UnitTypeSymbol));

    protected override BoundStatement Enumeration(BoundForStatement node, LabelSymbol end, LabelSymbol next)
    {
        var body = VisitLoopBody(node.Body, end, next);
        var iteration = node.Iteration;
        var get = iteration.GetEnumeratorMethod!;
        var iterator = services.Temporary("iterator", get.ReturnType);
        var collection = VisitExpression(node.Collection)!;
        var acquire = EnumeratorLowering.Acquire(get, collection);
        var receiver = new BoundLocalAccess(iterator);
        var scoped = !useExceptionHandling &&
            UseDisposalUtilities.TryResolveUseDisposeMethod(disposal, iterator.Type, false, out _, out _);
        var cleanup = useExceptionHandling ? EnumeratorLowering.Cleanup(disposal, receiver) : null;
        var declaration = Declare(iterator, acquire, scoped);
        var condition = EnumeratorLowering.Call(iteration.MoveNextMethod!, receiver);
        var current = EnumeratorLowering.Call(iteration.CurrentGetter!, receiver);
        var statements = new List<BoundStatement>(7);
        if (cleanup is null)
        {
            statements.Add(declaration);
            return Finish(statements, node.Local, body, end, next, condition, current,
                disposables: scoped ? ImmutableArray.Create(iterator) : ImmutableArray<LocalSymbol>.Empty);
        }

        var loop = Finish(statements, node.Local, body, end, next, condition, current);
        return new BoundBlockStatement([declaration, new BoundTryStatement(loop, [], cleanup)]);
    }
}
