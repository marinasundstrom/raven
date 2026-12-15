using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface IteratorBodyServices : TypeInferenceMatchingServices
{
    BinaryOperatorServices Operators { get; }
    UseLoweringServices Disposal { get; }
    NamedTypeSymbol? ResetExceptionType { get; }
    BoundBlockStatement RewriteAwaitFor(MethodSymbol method, BoundBlockStatement body);
    IteratorMoveNextRewriter CreateMoveNextRewriter(SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol owner);
    bool ContainsAwait(BoundBlockStatement body);
    BoundBlockStatement RewriteAsync(SourceMethodSymbol method, BoundBlockStatement body);
}

internal static class IteratorBodyLowering
{
    internal static void Ensure(IteratorBodyServices services, SynthesizedIteratorTypeSymbol machine, BoundBlockStatement body)
    {
        if (machine.MoveNextBody is null)
            machine.SetMoveNextBody(CreateMoveNextBody(services, machine, body));

        EnsureIteratorHelpers(services, machine);
    }

    private static BoundBlockStatement CreateMoveNextBody(
        IteratorBodyServices services,
        SynthesizedIteratorTypeSymbol stateMachine,
        BoundBlockStatement body)
    {
        stateMachine.SetOriginalBody(body);
        body = YieldFromLowerer.Rewrite(stateMachine.IteratorMethod, services, body);
        body = services.RewriteAwaitFor(stateMachine.IteratorMethod, body);
        var targetMethod = stateMachine.AsyncMoveNextMethod ?? stateMachine.MoveNextMethod;
        var builder = services.CreateMoveNextRewriter(stateMachine, targetMethod);
        var moveNext = builder.Rewrite(body);

        if (stateMachine.DisposeBody is null && builder.DisposeBody is not null)
            stateMachine.SetDisposeBody(builder.DisposeBody);

        if (stateMachine.IteratorMethod is not SourceLambdaSymbol &&
            stateMachine.AsyncMoveNextMethod is { } asyncMoveNextMethod &&
            services.ContainsAwait(moveNext))
        {
            var asyncMoveNextBody = services.RewriteAsync(asyncMoveNextMethod, moveNext);
            stateMachine.SetAsyncMoveNextBody(asyncMoveNextBody);

            return new BoundBlockStatement([new BoundReturnStatement(new BoundLiteralExpression(
                BoundLiteralExpressionKind.FalseLiteral, false, services.GetSpecialType(SpecialType.System_Boolean)))]);
        }

        return moveNext;
    }

    private static BoundBlockStatement CreateAsyncGetEnumeratorBody(
        IteratorBodyServices services,
        SynthesizedIteratorTypeSymbol stateMachine)
    {
        var method = stateMachine.AsyncGetEnumeratorMethod!;
        BoundStatement? cancellation = null;
        if (stateMachine.EnumeratorCancellationParameter is { } cancellationParameter &&
            stateMachine.EnumeratorCancellationOriginalParameterField is { } originalCancellationField &&
            stateMachine.ParameterFieldMap.TryGetValue(cancellationParameter, out var effectiveCancellationField))
        {
            var enumeratorCancellationToken = method.Parameters[0];
            cancellation = IteratorCancellationLowering.Create(
                services.Operators,
                originalCancellationField,
                effectiveCancellationField,
                stateMachine.CombinedTokensField,
                enumeratorCancellationToken);
        }

        return IteratorHelperLowering.GetEnumerator(services, stateMachine, stateMachine.StateField,
            method.ReturnType, cancellation);
    }

    private static void EnsureIteratorHelpers(IteratorBodyServices services, SynthesizedIteratorTypeSymbol stateMachine)
    {
        if (stateMachine.CurrentGetterBody is null)
        {
            var body = IteratorHelperLowering.Current(services, stateMachine.CurrentField, stateMachine.CurrentField.Type);
            stateMachine.SetCurrentGetterBody(body);
        }

        if (stateMachine.NonGenericCurrentGetterBody is null)
        {
            var body = IteratorHelperLowering.Current(services, stateMachine.CurrentField,
                services.GetSpecialType(SpecialType.System_Object));
            stateMachine.SetNonGenericCurrentGetterBody(body);
        }

        if (stateMachine.DisposeMethod is not null && stateMachine.DisposeBody is null)
        {
            var body = IteratorHelperLowering.Dispose(stateMachine.StateField, services.GetSpecialType(SpecialType.System_Unit));
            stateMachine.SetDisposeBody(body);
        }

        if (stateMachine.AsyncDisposeMethod is not null && stateMachine.AsyncDisposeBody is null)
        {
            var body = IteratorDisposalLowering.BuildAsync(services.Disposal, stateMachine.StateField,
                stateMachine.CombinedTokensField, stateMachine.DisposeBody);
            stateMachine.SetAsyncDisposeBody(services.RewriteAsync(stateMachine.AsyncDisposeMethod, body));
        }

        if (stateMachine.ResetMethod is not null && stateMachine.ResetBody is null)
        {
            var body = IteratorHelperLowering.Reset(services.ResetExceptionType);
            stateMachine.SetResetBody(body);
        }

        if (stateMachine.GenericGetEnumeratorMethod is not null && stateMachine.GenericGetEnumeratorBody is null)
        {
            var body = IteratorHelperLowering.GetEnumerator(services, stateMachine, stateMachine.StateField,
                stateMachine.GenericGetEnumeratorMethod.ReturnType);
            stateMachine.SetGenericGetEnumeratorBody(body);
        }

        if (stateMachine.NonGenericGetEnumeratorMethod is not null && stateMachine.NonGenericGetEnumeratorBody is null)
        {
            var body = IteratorHelperLowering.GetEnumerator(services, stateMachine, stateMachine.StateField,
                stateMachine.NonGenericGetEnumeratorMethod.ReturnType);
            stateMachine.SetNonGenericGetEnumeratorBody(body);
        }

        if (stateMachine.AsyncMoveNextMethod is not null && stateMachine.AsyncMoveNextBody is null)
        {
            var body = IteratorHelperLowering.MoveNextAsync(services, stateMachine,
                stateMachine.MoveNextMethod, stateMachine.AsyncMoveNextMethod.ReturnType);
            stateMachine.SetAsyncMoveNextBody(body);
        }

        if (stateMachine.AsyncGetEnumeratorMethod is not null && stateMachine.AsyncGetEnumeratorBody is null)
        {
            var body = CreateAsyncGetEnumeratorBody(services, stateMachine);
            stateMachine.SetAsyncGetEnumeratorBody(body);
        }
    }
}
