using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class StatementBranchEmission
{
    internal static void EmitIf(Generator host, BoundIfStatement statement)
    {
        var scope = new Scope(host);
        var il = host.ILGenerator;
        var alternative = statement.ElseNode;
        var end = il.DefineLabel();
        var otherwise = alternative is null ? end : il.DefineLabel();

        new ExpressionGenerator(scope, statement.Condition).EmitBranchOpForCondition(statement.Condition, otherwise);
        new StatementGenerator(scope, statement.ThenNode).Emit();

        if (alternative is not null)
        {
            var thenTerminates = MethodBlockEmission.Terminates(statement.ThenNode);
            if (!thenTerminates)
                il.Emit(OpCodes.Br, end);

            il.MarkLabel(otherwise);
            new StatementGenerator(new Scope(host), alternative).Emit();
            if (thenTerminates && MethodBlockEmission.Terminates(alternative))
                return;
        }

        il.MarkLabel(end);
        host.MethodBodyGenerator.EmitDebugNop();
    }

    internal static void EmitLoopBranch(Generator host, LabelSymbol? target, bool isContinue)
    {
        Scope? source = null;
        for (var current = host.Parent; current is not null; current = current.Parent)
        {
            if (current is not Scope scope)
                continue;

            source ??= scope;
            if (scope.GetLoopTarget(target, isContinue) is not { } label)
                continue;

            DisposalEmission.EmitExit(source, scope);
            host.ILGenerator.Emit(ReferenceEquals(source.ExceptionRegion, scope.ExceptionRegion)
                ? OpCodes.Br : OpCodes.Leave, label);
            return;
        }
    }

    internal static void EmitBlock(Generator host, BoundBlockStatement block)
    {
        var scope = new Scope(host, block.LocalsToDispose);
        var explicitScope = block.IntroduceILScope && !host.IsInsideExceptionHandler;
        var body = host.MethodBodyGenerator;
        if (explicitScope)
            body.ILGenerator.BeginScope();

        try
        {
            // Forward branches need the destination's protected region and disposal scope.
            var statements = block.Statements as IReadOnlyList<BoundStatement> ?? block.Statements.ToArray();
            for (var i = 0; i < statements.Count; i++)
            {
                if (statements[i] is BoundLabeledStatement labeled)
                    body.RegisterLabelScope(labeled.Label, scope);
            }

            for (var i = 0; i < statements.Count; i++)
                new StatementGenerator(scope, statements[i]).Emit();

            DisposalEmission.EmitLocals(scope, block.LocalsToDispose);
        }
        finally
        {
            if (explicitScope)
                body.ILGenerator.EndScope();
        }
    }

    internal static void EmitLabeled(Generator host, BoundLabeledStatement statement, ImmutableArray<LabelSymbol> activeLabels)
    {
        if (host.Parent is not Scope scope)
            throw new InvalidOperationException("Labeled statements require an enclosing scope.");

        var body = host.MethodBodyGenerator;
        body.RegisterLabelScope(statement.Label, scope);
        body.ILGenerator.MarkLabel(body.GetOrCreateLabel(statement.Label));
        body.EmitDebugNop();

        var nested = statement.Statement;
        while (nested is BoundLabeledStatement labeled)
            nested = labeled.Statement;

        var labels = nested is BoundForStatement or BoundWhileStatement or BoundLoopStatement
            ? activeLabels.Add(statement.Label) : activeLabels;
        new StatementGenerator(scope, statement.Statement, labels).Emit();
    }

    internal static void EmitGoto(Generator host, BoundGotoStatement statement)
    {
        if (host.Parent is not Scope scope)
            throw new InvalidOperationException("Goto statements require an enclosing scope.");

        EmitTransfer(scope, statement.Target);
    }

    internal static void EmitConditionalGoto(Generator host, BoundConditionalGotoStatement statement)
    {
        if (host.Parent is not Scope scope)
            throw new InvalidOperationException("Conditional goto statements require an enclosing scope.");

        var il = host.ILGenerator;
        var skip = il.DefineLabel();
        new ExpressionGenerator(scope, statement.Condition).Emit();
        il.Emit(statement.JumpIfTrue ? OpCodes.Brfalse : OpCodes.Brtrue, skip);
        EmitTransfer(scope, statement.Target);
        il.MarkLabel(skip);
    }

    private static void EmitTransfer(Scope scope, LabelSymbol target)
    {
        var body = scope.MethodBodyGenerator;
        var destination = body.GetLabelScope(target);
        DisposalEmission.EmitExit(scope, destination);
        var leave = target is AsyncProtectedRegionExitLabelSymbol ||
            (destination is not null && !ReferenceEquals(scope.ExceptionRegion, destination.ExceptionRegion));
        body.ILGenerator.Emit(leave ? OpCodes.Leave : OpCodes.Br, body.GetOrCreateLabel(target));
    }
}
