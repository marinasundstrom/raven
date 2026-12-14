using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class IteratorLowerer
{
    public static bool ShouldRewrite(SourceMethodSymbol method, BoundBlockStatement block)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        return IteratorAnalysis.ContainsYield(block);
    }

    public static bool ShouldRewrite(SourceLambdaSymbol lambda, BoundBlockStatement block)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        return IteratorAnalysis.ContainsYield(block);
    }

    public static BoundBlockStatement Rewrite(SourceMethodSymbol method, BoundBlockStatement block)
    {
        if (method is null)
            throw new ArgumentNullException(nameof(method));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        var compilation = GetCompilation(method);

        var signature = IteratorAnalysis.Classify(compilation, method.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        method.MarkIterator(signature.Kind, signature.ElementType);

        if (method.IteratorStateMachine is null)
        {
            var stateMachine = compilation.CreateIteratorStateMachine(method, signature.Kind, signature.ElementType);
            method.SetIteratorStateMachine(stateMachine);
        }

        var iteratorType = method.IteratorStateMachine;
        if (iteratorType is null)
            throw new InvalidOperationException("Iterator state machine not created.");

        if (iteratorType.MoveNextBody is null)
        {
            var moveNextBody = CreateMoveNextBody(compilation, iteratorType, block);
            iteratorType.SetMoveNextBody(moveNextBody);
        }

        EnsureIteratorHelpers(compilation, iteratorType);

        return IteratorConstructionLowering.Rewrite(compilation, method, iteratorType);
    }

    public static BoundBlockStatement Rewrite(SourceLambdaSymbol lambda, BoundBlockStatement block, TypeSymbol? selfType = null)
    {
        if (lambda is null)
            throw new ArgumentNullException(nameof(lambda));
        if (block is null)
            throw new ArgumentNullException(nameof(block));

        var compilation = GetCompilation(lambda);

        var signature = IteratorAnalysis.Classify(compilation, lambda.ReturnType);
        if (signature.Kind == IteratorMethodKind.None)
            return block;

        lambda.MarkIterator(signature.Kind, signature.ElementType);

        if (lambda.IteratorStateMachine is null ||
            (selfType is not null &&
             lambda.IteratorStateMachine.ThisField is { } thisField &&
             !SymbolEqualityComparer.Default.Equals(thisField.Type, selfType)))
        {
            var stateMachine = compilation.CreateIteratorStateMachine(lambda, signature.Kind, signature.ElementType, selfType);
            lambda.SetIteratorStateMachine(stateMachine);
        }

        var iteratorType = lambda.IteratorStateMachine;
        if (iteratorType is null)
            throw new InvalidOperationException("Iterator state machine not created.");

        if (iteratorType.MoveNextBody is null)
        {
            var moveNextBody = CreateMoveNextBody(compilation, iteratorType, block);
            iteratorType.SetMoveNextBody(moveNextBody);
        }

        EnsureIteratorHelpers(compilation, iteratorType);

        return IteratorConstructionLowering.Rewrite(compilation, lambda, iteratorType);
    }

    private static BoundBlockStatement CreateMoveNextBody(
        Compilation compilation,
        SynthesizedIteratorTypeSymbol stateMachine,
        BoundBlockStatement body)
    {
        stateMachine.SetOriginalBody(body);
        body = YieldFromLowerer.Rewrite(stateMachine.IteratorMethod, compilation, body);
        body = AwaitForLowerer.Rewrite(stateMachine.IteratorMethod, body);
        var targetMethod = stateMachine.AsyncMoveNextMethod ?? stateMachine.MoveNextMethod;
        var builder = new MoveNextBuilder(compilation, stateMachine, targetMethod);
        var moveNext = builder.Rewrite(body);

        if (stateMachine.DisposeBody is null && builder.DisposeBody is not null)
            stateMachine.SetDisposeBody(builder.DisposeBody);

        if (stateMachine.IteratorMethod is not SourceLambdaSymbol &&
            stateMachine.AsyncMoveNextMethod is { } asyncMoveNextMethod &&
            AsyncLowerer.ContainsAwait(moveNext))
        {
            var asyncMoveNextBody = AsyncLowerer.Rewrite(asyncMoveNextMethod, moveNext);
            stateMachine.SetAsyncMoveNextBody(asyncMoveNextBody);

            return new BoundBlockStatement(new BoundStatement[]
            {
                new BoundReturnStatement(new BoundLiteralExpression(
                    BoundLiteralExpressionKind.NumericLiteral,
                    0,
                    compilation.GetSpecialType(SpecialType.System_Boolean))),
            });
        }

        return moveNext;
    }

    private static BoundBlockStatement CreateAsyncGetEnumeratorBody(
        Compilation compilation,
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
                compilation,
                originalCancellationField,
                effectiveCancellationField,
                stateMachine.CombinedTokensField,
                enumeratorCancellationToken);
        }

        return IteratorHelperLowering.GetEnumerator(compilation, stateMachine, stateMachine.StateField,
            method.ReturnType, cancellation);
    }

    private static void EnsureIteratorHelpers(Compilation compilation, SynthesizedIteratorTypeSymbol stateMachine)
    {
        if (stateMachine.CurrentGetterBody is null)
        {
            var body = IteratorHelperLowering.Current(compilation, stateMachine.CurrentField, stateMachine.CurrentField.Type);
            stateMachine.SetCurrentGetterBody(body);
        }

        if (stateMachine.NonGenericCurrentGetterBody is null)
        {
            var body = IteratorHelperLowering.Current(compilation, stateMachine.CurrentField,
                compilation.GetSpecialType(SpecialType.System_Object));
            stateMachine.SetNonGenericCurrentGetterBody(body);
        }

        if (stateMachine.DisposeMethod is not null && stateMachine.DisposeBody is null)
        {
            var body = IteratorHelperLowering.Dispose(stateMachine.StateField, compilation.GetSpecialType(SpecialType.System_Unit));
            stateMachine.SetDisposeBody(body);
        }

        if (stateMachine.AsyncDisposeMethod is not null && stateMachine.AsyncDisposeBody is null)
        {
            var body = IteratorDisposalLowering.BuildAsync(compilation, stateMachine.StateField,
                stateMachine.CombinedTokensField, stateMachine.DisposeBody);
            stateMachine.SetAsyncDisposeBody(AsyncLowerer.Rewrite(stateMachine.AsyncDisposeMethod, body));
        }

        if (stateMachine.ResetMethod is not null && stateMachine.ResetBody is null)
        {
            var body = IteratorHelperLowering.Reset(compilation.GetTypeByMetadataName("System.NotSupportedException") as NamedTypeSymbol);
            stateMachine.SetResetBody(body);
        }

        if (stateMachine.GenericGetEnumeratorMethod is not null && stateMachine.GenericGetEnumeratorBody is null)
        {
            var body = IteratorHelperLowering.GetEnumerator(compilation, stateMachine, stateMachine.StateField,
                stateMachine.GenericGetEnumeratorMethod.ReturnType);
            stateMachine.SetGenericGetEnumeratorBody(body);
        }

        if (stateMachine.NonGenericGetEnumeratorMethod is not null && stateMachine.NonGenericGetEnumeratorBody is null)
        {
            var body = IteratorHelperLowering.GetEnumerator(compilation, stateMachine, stateMachine.StateField,
                stateMachine.NonGenericGetEnumeratorMethod.ReturnType);
            stateMachine.SetNonGenericGetEnumeratorBody(body);
        }

        if (stateMachine.AsyncMoveNextMethod is not null && stateMachine.AsyncMoveNextBody is null)
        {
            var body = IteratorHelperLowering.MoveNextAsync(compilation, stateMachine,
                stateMachine.MoveNextMethod, stateMachine.AsyncMoveNextMethod.ReturnType);
            stateMachine.SetAsyncMoveNextBody(body);
        }

        if (stateMachine.AsyncGetEnumeratorMethod is not null && stateMachine.AsyncGetEnumeratorBody is null)
        {
            var body = CreateAsyncGetEnumeratorBody(compilation, stateMachine);
            stateMachine.SetAsyncGetEnumeratorBody(body);
        }
    }

    private static Compilation GetCompilation(MethodSymbol method)
    {
        if (method.ContainingAssembly is SourceAssemblySymbol sourceAssembly)
            return sourceAssembly.Compilation;

        throw new InvalidOperationException("Iterator lowering requires a source assembly method.");
    }

    private sealed class MoveNextBuilder(Compilation compilation, SynthesizedIteratorTypeSymbol machine, SourceMethodSymbol owner)
        : IteratorMoveNextRewriter(compilation, compilation, compilation, machine, owner)
    {
        protected override BoundExpression LowerMatchExpression(BoundMatchExpression expression) =>
            Lowerer.LowerExpression(owner, expression);

        protected override BoundStatement LowerMatchStatement(BoundMatchStatement statement) =>
            Lowerer.LowerStatement(owner, statement);
    }
}
