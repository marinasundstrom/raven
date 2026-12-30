using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal readonly struct AsyncMoveNextBody(
    SynthesizedAsyncStateMachineTypeSymbol machine,
    SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder,
    BinaryOperatorServices operators,
    UseLoweringServices disposal,
    bool propagateCancellation)
{
    internal BoundBlockStatement Build(Func<Symbol, BoundBlockStatement, BoundBlockStatement> lowerBlock)
    {
        var body = machine.OriginalBody ?? new BoundBlockStatement([]);
        AsyncLambdaClosureRewriter? closure = null;
        if (machine.ThisField is { } definition)
        {
            var receiver = machine.GetConstructedMembers(machine.AsyncMethod).ThisField;
            if (receiver is not null && machine.AsyncMethod.ContainingType is SynthesizedIteratorTypeSymbol iterator)
            {
                body = new AsyncIteratorReceiverRewriter(machine, iterator, receiver).Rewrite(body);
            }
            else
            {
                closure = new AsyncLambdaClosureRewriter(machine, receiver ?? definition);
                body = closure.Rewrite(body);
            }
        }

        var analysis = AsyncCleanupAnalysis.Inspect(body);
        var visitor = new AsyncStatementRewriter(machine, builder, analysis.DeferCompletion,
            propagateCancellation, operators, disposal);
        body = visitor.Rewrite(body);

        // A use declaration must survive await rewriting. Expand it before dispatch
        // so resume branches enter the final protected regions.
        var owner = machine.MoveNextMethod;
        if (analysis.HasUsingDeclaration)
            body = lowerBlock(owner, body);

        var entry = new LabelSymbolImplementation("state", owner, machine, machine.ContainingNamespace, [Location.None], []);
        var points = visitor.GetDispatches();
        var prologue = new List<BoundStatement>(points.Length + 2);
        body = AsyncStateDispatch.Rewrite(operators, owner, machine.StateField, body, entry, points, prologue);

        var cleanup = new AsyncCleanupLowering(disposal, machine);
        var resources = ImmutableArray<FieldSymbol>.CastUp(machine.HoistedLocalsToDispose);
        var entryBlock = CreateEntry(body, visitor, cleanup, resources);
        if (closure is not null)
            entryBlock = closure.Rewrite(entryBlock);

        prologue.Add(new BoundLabeledStatement(entry, entryBlock));
        var guarded = new BoundBlockStatement(prologue);
        BoundStatement dispatch = guarded;
        if (machine.Services.CaptureAsyncExceptions)
        {
            var exception = new SourceLocalSymbol("<>ex", machine.Services.GetSpecialType(SpecialType.System_Exception),
                true, owner, machine, machine.ContainingNamespace, [], []);
            var handler = cleanup.Catch(exception, machine.StateField, builder.BuilderField, builder.SetException, resources);
            dispatch = new BoundTryStatement(guarded, [handler], null, BoundTryStatementKind.AsyncDispatchGuard);
        }

        var result = visitor.CompletionResult;
        var moveNext = result is null
            ? new BoundBlockStatement([dispatch])
            : new BoundBlockStatement([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(result, new BoundDefaultValueExpression(result.Type))]),
                dispatch
            ]);
        return lowerBlock(owner, moveNext);
    }

    private BoundBlockStatement CreateEntry(BoundBlockStatement body, AsyncStatementRewriter visitor,
        AsyncCleanupLowering cleanup, ImmutableArray<FieldSymbol> resources)
    {
        var deferred = visitor.CompletionLabel;
        var statements = deferred is null ? new List<BoundStatement>(body.Statements) : new List<BoundStatement>(3) { body };
        // A deferred return leaves all source scopes before completing the task.
        var completion = deferred is null ? statements : new List<BoundStatement>(resources.Length + 3);
        cleanup.AppendResources(completion, resources);
        completion.Add(AsyncCompletionLowering.AssignState(machine, machine.StateField, -2, disposal.UnitTypeSymbol));
        var value = visitor.CompletionResult is { } result ? new BoundLocalAccess(result) : null;
        var call = AsyncCompletionLowering.SetResult(machine, builder.BuilderField, builder.SetResult, value);
        if (call is not null)
            completion.Add(call);
        completion.Add(new BoundReturnStatement(null));
        if (deferred is not null)
            statements.Add(new BoundLabeledStatement(deferred, new BoundBlockStatement(completion)));

        if (visitor.CancellationLabel is { } cancelled)
        {
            var method = AsyncCancellationProtocol.FindSetCancelled(builder.BuilderField.Type)!;
            var cancel = cleanup.Cancel(machine.StateField, builder.BuilderField, method, resources);
            statements.Add(new BoundLabeledStatement(cancelled, cancel));
        }

        return new BoundBlockStatement(statements, deferred is null ? body.LocalsToDispose : []);
    }
}
