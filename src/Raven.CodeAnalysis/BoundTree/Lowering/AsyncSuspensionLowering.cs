using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncSuspensionLowering(
    SynthesizedAsyncStateMachineTypeSymbol machine,
    SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder,
    bool propagateCancellation)
{
    private readonly TypeSymbol _unit = machine.Services.GetSpecialType(SpecialType.System_Unit);
    private int _nextResult;
    private int _nextLocal;

    internal List<AsyncResumePoint> Points { get; } = [];

    internal LabelSymbolImplementation? CancellationLabel { get; private set; }

    internal BoundBlockExpression Lower(BoundAwaitExpression node, ImmutableArray<BoundBlockStatement> guards)
    {
        var state = Points.Count;
        var label = new LabelSymbolImplementation($"state{state}", machine.MoveNextMethod, machine, machine.ContainingNamespace, [Location.None], []);
        Points.Add(new AsyncResumePoint(state, label, guards));

        var resultType = machine.SubstituteAsyncMethodTypeParameters(node.ResultType);
        var hasResult = resultType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit);
        var body = ImmutableArray.CreateBuilder<BoundStatement>(hasResult ? 5 : 4);
        SourceLocalSymbol? result = null;
        if (hasResult)
        {
            result = Local($"<>awaitResult{_nextResult++}", resultType);
            body.Add(Declare(result));
        }

        var type = machine.SubstituteAsyncMethodTypeParameters(node.AwaiterType);
        var field = machine.AddHoistedLocal($"<>awaiter{state}", type);
        var getAwaiter = new BoundInvocationExpression(node.GetAwaiterMethod, [], node.Expression);
        body.Add(Store(field, getAwaiter));
        var completed = new BoundMemberAccessExpression(Read(field), node.IsCompletedProperty);
        body.Add(new BoundIfStatement(completed, new BoundBlockStatement([]),
            new BoundBlockStatement([SetState(state), Schedule(field), new BoundReturnStatement(null)])));
        body.Add(new BoundLabeledStatement(label, Resume(node, field, result)));
        body.Add(new BoundExpressionStatement(result is null ? new BoundUnitExpression(_unit) : new BoundLocalAccess(result)));
        return new BoundBlockExpression(body.MoveToImmutable(), _unit);
    }

    private BoundBlockStatement Resume(BoundAwaitExpression node, SourceFieldSymbol field, SourceLocalSymbol? result)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(propagateCancellation ? 6 : 5);
        statements.Add(SetState(-1));
        var local = AwaiterLocal(field.Type);
        statements.Add(Declare(local));
        statements.Add(Assign(local, Read(field)));

        // The local owns the awaiter from here, including when GetResult throws.
        statements.Add(Store(field, new BoundDefaultValueExpression(field.Type)));
        var receiver = new BoundLocalAccess(local);
        if (propagateCancellation)
        {
            CancellationLabel ??= new AsyncProtectedRegionExitLabelSymbol("cancel", machine.MoveNextMethod, machine,
                machine.ContainingNamespace, [Location.None], []);
            var cancelled = AsyncCancellationProtocol.FindIsCancelled(field.Type)!;
            statements.Add(new BoundIfStatement(new BoundMemberAccessExpression(receiver, cancelled),
                new BoundBlockStatement([new BoundGotoStatement(CancellationLabel)])));
        }

        var call = new BoundInvocationExpression(node.GetResultMethod, [], receiver, requiresReceiverAddress: field.Type.IsValueType);
        statements.Add(result is null ? new BoundExpressionStatement(call) : Assign(result, call));
        return new BoundBlockStatement(statements.MoveToImmutable());
    }

    private BoundStatement Schedule(SourceFieldSymbol field)
    {
        var method = builder.AwaitOnCompleted
            ?? throw new InvalidOperationException("Async builder is missing AwaitOnCompleted/AwaitUnsafeOnCompleted.");
        if (method.IsGenericMethod)
            method = method.Construct(field.Type, machine);

        var parameters = method.Parameters;
        BoundExpression awaiter = parameters[0].RefKind == RefKind.None
            ? Read(field)
            : new BoundAddressOfExpression(field, field.Type, new BoundSelfExpression(machine));
        var byRef = parameters[1].RefKind != RefKind.None;
        // A heap machine needs addressable storage for a by-ref builder parameter.
        var local = byRef && !machine.IsValueType ? AwaiterLocal(machine) : null;
        BoundExpression state = !byRef ? new BoundSelfExpression(machine)
            : local is null ? new BoundAddressOfExpression(machine, machine)
            : new BoundAddressOfExpression(local, machine);
        var call = new BoundExpressionStatement(new BoundInvocationExpression(method, [awaiter, state],
            Read(builder.BuilderField), requiresReceiverAddress: builder.BuilderField.Type.IsValueType));
        return local is null ? call : new BoundBlockStatement([Declare(local, new BoundSelfExpression(machine)), call]);
    }

    private SourceLocalSymbol AwaiterLocal(TypeSymbol type) => Local($"<>awaiterLocal{_nextLocal++}", type);

    private SourceLocalSymbol Local(string name, TypeSymbol type) =>
        new(name, type, true, machine.MoveNextMethod, machine, machine.ContainingNamespace, [Location.None], []);

    private static BoundLocalDeclarationStatement Declare(SourceLocalSymbol local, BoundExpression? value = null) =>
        new([new BoundVariableDeclarator(local, value)]);

    private BoundExpressionStatement Assign(SourceLocalSymbol local, BoundExpression value) =>
        new(new BoundLocalAssignmentExpression(local, new BoundLocalAccess(local), value, _unit));

    private BoundMemberAccessExpression Read(FieldSymbol field) => new(new BoundSelfExpression(machine), field);

    private BoundAssignmentStatement Store(FieldSymbol field, BoundExpression value) =>
        new(new BoundFieldAssignmentExpression(new BoundSelfExpression(machine), field, value, _unit,
            requiresReceiverAddress: machine.IsValueType));

    private BoundAssignmentStatement SetState(int state) =>
        AsyncCompletionLowering.AssignState(machine, machine.StateField, state, _unit);
}
