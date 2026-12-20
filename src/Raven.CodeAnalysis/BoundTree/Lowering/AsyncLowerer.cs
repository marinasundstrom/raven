using System;
using System.Collections.Generic;

using Microsoft.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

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

    private static BoundBlockStatement LowerBeforeAsyncRewrite(Compilation compilation, Symbol symbol, BoundBlockStatement body)
    {
        if (symbol is null)
            throw new ArgumentNullException(nameof(symbol));
        if (body is null)
            throw new ArgumentNullException(nameof(body));

        body = ConditionalCallRewriter.Rewrite(body);
        body = AsyncForLowerer.Rewrite(symbol, body, compilation, compilation,
            useExceptionHandling: compilation.Options.RuntimeDisposalContract is not { UseExceptionHandling: false });
        if (!compilation.IsRuntimeAsyncEnabled)
        {
            var stateMachineHasUsingDeclaration = AsyncCleanupAnalysis.Inspect(body).HasUsingDeclaration;
            var preStateMachineExpressionLowerer = new AsyncControlFlowExpressionLowerer(compilation, symbol);
            var preStateMachineExpressionsLowered = preStateMachineExpressionLowerer.Rewrite(body);

            // For state-machine async we must still preserve implicit returns (last expression in a block)
            // without lowering `use` declarations into try/finally (which would dispose too early on suspension).
            var withImplicitReturn = RewriteImplicitReturnIfNeeded(compilation, symbol, preStateMachineExpressionsLowered);
            return stateMachineHasUsingDeclaration
                ? withImplicitReturn
                : Lowerer.LowerBlock(symbol, withImplicitReturn);
        }

        var hadUsingDeclaration = AsyncCleanupAnalysis.Inspect(body).HasUsingDeclaration;
        var normalizedUseDeclarations = hadUsingDeclaration
            ? new AsyncUseDeclarationLowerer(compilation).Rewrite(body)
            : body;

        // Normalize using declarations into try/finally before await/state-machine
        // rewriting so dispatch guards are computed against final protected regions.
        // Match and propagation expressions must expose their control flow before
        // async rewriting plans resume dispatch and completion cleanup.
        var expressionLowerer = new AsyncControlFlowExpressionLowerer(compilation, symbol);
        var withExpressionsLowered = expressionLowerer.Rewrite(normalizedUseDeclarations);

        // Lower propagate and other general block constructs after the async pre-normalization
        // steps so introduced locals/flow align with the final pre-state-machine shape.
        if (hadUsingDeclaration)
            return withExpressionsLowered;

        return Lowerer.LowerBlock(symbol, withExpressionsLowered);
    }

    private static BoundBlockStatement RewriteImplicitReturnIfNeeded(Compilation compilation, Symbol symbol, BoundBlockStatement body)
    {
        TypeSymbol? returnType = symbol switch
        {
            MethodSymbol m => m.ReturnType,
            _ => null
        };

        if (returnType is null)
            return body;

        var unitType = compilation.GetSpecialType(SpecialType.System_Unit);

        return ImplicitReturnRewriter.RewriteIfNeeded(returnType, unitType, body);
    }

    private sealed class AsyncControlFlowExpressionLowerer(Compilation compilation, Symbol containingSymbol) : BoundTreeRewriter
    {
        private int _rewriteOrdinal;
        private int _awaitCount;

        public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;

        public BoundBlockStatement Rewrite(BoundBlockStatement body)
        {
            return (BoundBlockStatement)VisitStatement(body)!;
        }

        public override BoundNode? VisitAwaitExpression(BoundAwaitExpression node)
        {
            _awaitCount++;
            return base.VisitAwaitExpression(node);
        }

        public override BoundNode? VisitBinaryExpression(BoundBinaryExpression node)
        {
            var left = (BoundExpression)Visit(node.Left)!;
            var beforeRight = _awaitCount;
            var right = (BoundExpression)Visit(node.Right)!;
            if (beforeRight == _awaitCount ||
                node.Operator.OperatorKind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr ||
                left.Type is null || right.Type is null)
                return node.Update(left, node.Operator, right);

            // MoveNext resumes with an empty evaluation stack. Snapshot even local
            // reads before the right side can mutate them, then let capture analysis
            // hoist only the values that live across suspension.
            var first = Temporary("left", left.Type);
            var second = Temporary("right", right.Type);
            return new BoundBlockExpression([
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(first, left)]),
                new BoundLocalDeclarationStatement([new BoundVariableDeclarator(second, right)]),
                new BoundExpressionStatement(node.Update(new BoundLocalAccess(first), node.Operator, new BoundLocalAccess(second)))
            ], compilation.GetSpecialType(SpecialType.System_Unit));

            SourceLocalSymbol Temporary(string name, TypeSymbol type) => new(
                $"<{name}>__async{_rewriteOrdinal++}", type, false, containingSymbol,
                containingSymbol.ContainingType, containingSymbol.ContainingNamespace, [Location.None], []);
        }

        public override BoundNode? VisitMatchStatement(BoundMatchStatement node)
        {
            var rewritten = (BoundMatchStatement?)base.VisitMatchStatement(node) ?? node;
            var lowered = Lowerer.LowerStatement(containingSymbol, rewritten);
            return RewriteLoweredLabels(lowered);
        }

        public override BoundNode? VisitMatchExpression(BoundMatchExpression node)
        {
            var rewritten = (BoundMatchExpression?)base.VisitMatchExpression(node) ?? node;
            var lowered = Lowerer.LowerExpression(containingSymbol, rewritten);
            return (BoundExpression)RewriteLoweredLabels(lowered);
        }

        public override BoundNode? VisitPropagateExpression(BoundPropagateExpression node)
        {
            // Propagation introduces early returns and protected regions. Expose
            // them before await rewriting so suspension dispatch and resource
            // cleanup see the same control flow as explicit source returns.
            var rewritten = (BoundPropagateExpression?)base.VisitPropagateExpression(node) ?? node;
            var lowered = Lowerer.LowerExpression(containingSymbol, rewritten);
            return (BoundExpression)RewriteLoweredLabels(lowered);
        }

        private BoundNode RewriteLoweredLabels(BoundNode lowered)
        {
            var rewriter = new LoweredLabelUniquifier(_rewriteOrdinal++);
            return rewriter.Visit(lowered)!;
        }

        private sealed class LoweredLabelUniquifier : BoundTreeRewriter
        {
            private readonly int _ordinal;
            private readonly Dictionary<LabelSymbol, LabelSymbol> _labelMap = new(SymbolEqualityComparer.Default);

            public LoweredLabelUniquifier(int ordinal)
            {
                _ordinal = ordinal;
            }

            public override LabelSymbol VisitLabel(LabelSymbol label)
            {
                if (_labelMap.TryGetValue(label, out var mapped))
                    return mapped;

                var containingType = label.ContainingType as NamedTypeSymbol;
                var renamed = new LabelSymbolImplementation(
                    $"{label.Name}__async{_ordinal}",
                    label.ContainingSymbol,
                    containingType,
                    label.ContainingNamespace,
                    [Location.None],
                    Array.Empty<SyntaxReference>());

                _labelMap[label] = renamed;
                return renamed;
            }
        }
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
