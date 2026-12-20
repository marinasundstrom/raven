using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncStatementRewriter(
    SynthesizedAsyncStateMachineTypeSymbol machine,
    SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builder,
    bool deferCompletion,
    bool propagateCancellation,
    BinaryOperatorServices operators,
    UseLoweringServices disposal) : AsyncAwaitRewriter(machine, builder, propagateCancellation, operators)
{
    private readonly AsyncCleanupLowering _cleanup = new(disposal, machine);
    private readonly TypeSymbol _unit = disposal.UnitTypeSymbol;

    internal LabelSymbolImplementation? CompletionLabel { get; } = deferCompletion
        ? new AsyncProtectedRegionExitLabelSymbol("complete", machine.MoveNextMethod, machine, machine.ContainingNamespace,
            [Location.None], [])
        : null;

    internal SourceLocalSymbol? CompletionResult { get; } =
        deferCompletion && builder.SetResult is { Parameters.Length: 1 } method
            ? new SourceLocalSymbol("$asyncCompletionResult", machine.SubstituteStateMachineTypeParameters(method.Parameters[0].Type),
                true, machine.MoveNextMethod, machine, machine.ContainingNamespace, [Location.None], [])
            : null;

    internal BoundBlockStatement Rewrite(BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(body);
        Storage.Capture(body);
        return RewriteBlock(body, appendCleanup: false);
    }

    public override BoundNode VisitBlockStatement(BoundBlockStatement node) => RewriteBlock(node, appendCleanup: true);

    private BoundBlockStatement RewriteBlock(BoundBlockStatement node, bool appendCleanup)
    {
        var statements = new List<BoundStatement>();
        var scopes = Storage.Scopes;
        var depth = scopes.Count;
        scopes.Enter(node.LocalsToDispose);
        try
        {
            foreach (var statement in node.Statements)
            {
                var rewritten = VisitStatement(statement);
                if (rewritten is BoundBlockStatement { LocalsToDispose.IsEmpty: true } block)
                    statements.AddRange(block.Statements);
                else
                    statements.Add(rewritten);
            }

            // The outermost scope is cleaned up by the shared completion path.
            if (appendCleanup && scopes.Count > depth)
                Storage.AppendCleanup(_cleanup, statements, depth);
        }
        finally
        {
            scopes.Exit(node.LocalsToDispose);
        }

        return new BoundBlockStatement(statements, Storage.FilterLocalsToDispose(node.LocalsToDispose), node.IntroduceILScope);
    }

    private BoundBlockStatement? Transfer(LabelSymbol target, BoundGotoStatement? branch = null)
    {
        var depth = Storage.Scopes.RetainedDepth(target);
        if (depth == Storage.Scopes.Count)
            return null;

        var statements = new List<BoundStatement>();
        Storage.AppendCleanup(_cleanup, statements, depth);
        if (statements.Count == 0)
            return null;

        statements.Add(branch ?? new BoundGotoStatement(target));
        return new BoundBlockStatement(statements);
    }

    public override BoundNode VisitGotoStatement(BoundGotoStatement node) => (BoundStatement?)Transfer(node.Target, node) ?? node;

    public override BoundNode VisitConditionalGotoStatement(BoundConditionalGotoStatement node)
    {
        var condition = VisitExpression(node.Condition) ?? node.Condition;
        var transfer = Transfer(node.Target);
        if (transfer is null)
            return node.Update(node.Target, condition, node.JumpIfTrue);

        return node.JumpIfTrue
            ? new BoundIfStatement(condition, transfer)
            : new BoundIfStatement(condition, new BoundBlockStatement([]), transfer);
    }

    public override BoundNode VisitExpressionStatement(BoundExpressionStatement node)
    {
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        return expression is BoundBlockExpression block
            ? new BoundBlockStatement(block.Statements, block.LocalsToDispose, block.IntroduceILScope)
            : node.Update(expression);
    }

    public override BoundNode VisitReturnExpression(BoundReturnExpression node)
    {
        // A return in expression position must also complete the void MoveNext method.
        var block = Complete(node.Expression);
        return new BoundBlockExpression(block.Statements, node.Type!, block.LocalsToDispose, block.IntroduceILScope);
    }

    public override BoundNode VisitReturnStatement(BoundReturnStatement node) => Complete(node.Expression);

    private BoundBlockStatement Complete(BoundExpression? expression)
    {
        var value = VisitExpression(expression) ?? expression;
        var block = value as BoundBlockExpression;
        var statements = block?.Statements.ToList() ?? new List<BoundStatement>(4);
        if (block is not null)
        {
            value = null;
            if (statements.Count > 0 && statements[^1] is BoundExpressionStatement tail)
            {
                value = tail.Expression;
                statements.RemoveAt(statements.Count - 1);
            }
        }

        if (AsyncCompletionLowering.IsEmpty(value, builder.SetResult is { Parameters.Length: 1 }))
            value = null;

        // Evaluate control flow before loading the builder receiver for SetResult.
        if (value is not null and not BoundLocalAccess)
        {
            var name = value is BoundMatchExpression ? "$matchReturnResult" : "$asyncReturnResult";
            var type = Substituter.VisitType(value.Type ?? machine.Services.ErrorTypeSymbol);
            var local = new SourceLocalSymbol(name, type, true, machine.MoveNextMethod, machine,
                machine.ContainingNamespace, [Location.None], []);
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
            value = new BoundLocalAccess(local);
        }

        if (CompletionLabel is { } label)
        {
            if (CompletionResult is { } result && value is not null)
                statements.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(
                    result, new BoundLocalAccess(result), value, _unit)));

            // Leave handlers and disposal scopes before publishing completion.
            statements.Add(new BoundGotoStatement(label));
        }
        else
        {
            statements.Add(AsyncCompletionLowering.AssignState(machine, machine.StateField, -2, _unit));
            var call = AsyncCompletionLowering.SetResult(machine, builder.BuilderField, builder.SetResult, value);
            if (call is not null)
                statements.Add(call);
            statements.Add(new BoundReturnStatement(null));
        }

        return new BoundBlockStatement(statements, block?.LocalsToDispose ?? [], block?.IntroduceILScope ?? true);
    }
}
