using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class IteratorMoveNextBody(IteratorStateDispatch dispatch, MethodSymbol owner,
    NamedTypeSymbol machine, FieldSymbol state, FieldSymbol current, TypeSymbol boolType, TypeSymbol unitType)
{
    private readonly IteratorState _start = dispatch.Allocate();
    private readonly SourceLocalSymbol _result = new("<>result", boolType, true, owner, machine, machine.ContainingNamespace, [Location.None], []);
    private readonly AsyncProtectedRegionExitLabelSymbol _exit = new("<>Return", owner, machine, machine.ContainingNamespace, [Location.None], []);

    internal BoundBlockStatement Build(BoundBlockStatement body)
    {
        var declarator = new BoundVariableDeclarator(_result, Boolean(false));
        var statements = new List<BoundStatement>(dispatch.Count + 6)
        {
            new BoundLocalDeclarationStatement(ImmutableArray.Create(declarator))
        };
        dispatch.AppendTo(statements);
        statements.Add(Return(null));

        var original = body.Statements.ToImmutableArray();
        var entry = ImmutableArray.CreateBuilder<BoundStatement>(original.Length + 1);
        entry.Add(SetState(-1));
        entry.AddRange(original);
        var block = new BoundBlockStatement(entry.MoveToImmutable(), body.LocalsToDispose, body.IntroduceILScope);
        statements.Add(new BoundLabeledStatement(_start.Label, block));
        statements.Add(SetState(-1));
        statements.Add(Return(null));

        var result = new BoundReturnStatement(new BoundLocalAccess(_result));
        statements.Add(new BoundLabeledStatement(_exit, new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(result))));
        return new BoundBlockStatement(statements);
    }

    internal BoundBlockStatement Suspend(IteratorState resume, BoundExpression value)
    {
        var store = new BoundFieldAssignmentExpression(new BoundSelfExpression(machine), current, value, unitType);
        var reset = new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(SetState(-1)));
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(
            new BoundAssignmentStatement(store), SetState(resume.Value), Return(Boolean(true)),
            new BoundLabeledStatement(resume.Label, reset)));
    }

    internal BoundBlockStatement Return(BoundExpression? expression)
    {
        var assignment = new BoundLocalAssignmentExpression(_result, new BoundLocalAccess(_result), expression ?? Boolean(false), unitType);
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(
            new BoundAssignmentStatement(assignment), new BoundGotoStatement(_exit)));
    }

    private BoundAssignmentStatement SetState(int value)
    {
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, value, state.Type);
        return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(new BoundSelfExpression(machine), state, literal, unitType));
    }

    private BoundLiteralExpression Boolean(bool value) =>
        new(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, value, boolType);
}
