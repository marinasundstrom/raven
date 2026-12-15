using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

// Local carrier state for match, argument and return checks. Only possibly
// inactive locals need storage. An empty set is reachable, null is unreachable.
internal static class StructUnionDefaultStateFlow
{
    public static bool ContentsMayBeDefault(BoundExpression expression, SyntaxNode matchSyntax,
        Func<SyntaxNode, BoundNode?> getBoundNode) => ExpressionMayBeDefault(expression, matchSyntax, getBoundNode);

    public static bool ExpressionMayBeDefault(BoundExpression expression, SyntaxNode expressionSyntax,
        Func<SyntaxNode, BoundNode?> getBoundNode)
    {
        if (expression is BoundDefaultValueExpression)
            return true;

        if (expression is BoundParameterAccess or BoundSelfExpression or BoundUnionCaseExpression)
            return false;

        var states = new HashSet<LocalSymbol>(SymbolEqualityComparer.Default);
        foreach (var statement in expressionSyntax.AncestorsAndSelf().OfType<StatementSyntax>().Reverse())
        {
            foreach (var prior in GetPriorStatements(statement))
            {
                if (getBoundNode(prior) is not BoundStatement bound)
                    continue;
                if (Apply(bound, states, null) is not { } next)
                    return false;
                states = next;
            }
        }
        return MayBeDefault(expression, states);
    }

    private static IEnumerable<StatementSyntax> GetPriorStatements(StatementSyntax statement)
    {
        switch (statement.Parent)
        {
            case GlobalStatementSyntax global when global.Parent is CompilationUnitSyntax unit:
                foreach (var member in unit.Members)
                {
                    if (ReferenceEquals(member, global))
                        yield break;
                    if (member is GlobalStatementSyntax prior)
                        yield return prior.Statement;
                }
                break;
            case BlockStatementSyntax body:
                foreach (var prior in body.Statements)
                {
                    if (ReferenceEquals(prior, statement))
                        yield break;
                    yield return prior;
                }
                break;
            case BlockSyntax block:
                foreach (var prior in block.Statements)
                {
                    if (ReferenceEquals(prior, statement))
                        yield break;
                    yield return prior;
                }
                break;
        }
    }

    private static bool MayBeDefault(BoundExpression expression, HashSet<LocalSymbol> states) => expression switch
    {
        BoundDefaultValueExpression => true,
        BoundParenthesizedExpression grouped => MayBeDefault(grouped.Expression, states),
        BoundConversionExpression conversion => MayBeDefault(conversion.Expression, states),
        BoundRequiredResultExpression required => MayBeDefault(required.Operand, states),
        BoundReturnExpression { Expression: { } value } => MayBeDefault(value, states),
        BoundBlockExpression block => BlockMayBeDefault(block, states),
        BoundMatchExpression match => MatchMayBeDefault(match, states),
        BoundLocalAccess access => states.Contains(access.Local),
        BoundFieldAccess or BoundPropertyAccess or BoundMemberAccessExpression { Member: FieldSymbol or PropertySymbol }
            => IsCarrier(expression.Type),
        BoundIfExpression branch => MayBeDefault(branch.ThenBranch, states) ||
            branch.ElseBranch is { } alternative && MayBeDefault(alternative, states),
        _ => false
    };

    private static bool BlockMayBeDefault(BoundBlockExpression block, HashSet<LocalSymbol> states)
    {
        var current = Clone(states);
        BoundStatement? previous = null;
        foreach (var statement in block.Statements)
        {
            if (previous is not null)
            {
                if (Apply(previous, current, null) is not { } next)
                    return false;
                current = next;
            }
            previous = statement;
        }
        return previous is BoundExpressionStatement last && MayBeDefault(last.Expression, current);
    }

    private static bool MatchMayBeDefault(BoundMatchExpression expression, HashSet<LocalSymbol> states)
    {
        if (!expression.Arms.IsDefaultOrEmpty)
        {
            foreach (var arm in expression.Arms)
                if (MayBeDefault(arm.Expression, states))
                    return true;
        }
        return false;
    }

    // Each path owns its set. Clone only when two paths need the same input.
    private static HashSet<LocalSymbol>? Apply(BoundStatement statement, HashSet<LocalSymbol> states,
        Transfers? transfers, LabelSymbol? label = null)
    {
        switch (statement)
        {
            case BoundLocalDeclarationStatement declaration:
                foreach (var item in declaration.Declarators)
                    if (IsCarrier(item.Local.Type))
                        Set(states, item.Local, item.Initializer is null || MayBeDefault(item.Initializer, states));
                break;
            case BoundAssignmentStatement assignment:
                ApplyAssignment(assignment.Expression, states);
                break;
            case BoundExpressionStatement expression:
                ApplyAssignment(expression.Expression, states);
                break;
            case BoundBlockStatement block:
                foreach (var child in block.Statements)
                {
                    if (Apply(child, states, transfers) is not { } next)
                        return null;
                    states = next;
                }
                break;
            case BoundIfStatement branch:
                var thenStates = Apply(branch.ThenNode, Clone(states), transfers);
                var elseStates = branch.ElseNode is null ? states : Apply(branch.ElseNode, states, transfers);
                return Join(thenStates, elseStates);
            case BoundLabeledStatement labeled:
                return Apply(labeled.Statement, states, transfers, labeled.Label);
            case BoundLoopStatement loop:
                return ApplyLoop(loop.Body, states, transfers, label, false);
            case BoundWhileStatement conditional:
                return ApplyLoop(conditional.Body, states, transfers, label, true);
            case BoundForStatement iteration:
                return ApplyLoop(iteration.Body, states, transfers, label, true);
            case BoundReturnStatement:
            case BoundThrowStatement:
                return null;
            case BoundBreakStatement stop:
                transfers?.Record(states, stop.TargetLabel, false);
                return null;
            case BoundContinueStatement jump:
                transfers?.Record(states, jump.TargetLabel, true);
                return null;
            case BoundLockStatement locked:
                return Apply(locked.Body, states, transfers);
            case BoundTryStatement attempt:
                return ApplyTry(attempt, states, transfers);
        }
        return states;
    }

    private static void ApplyAssignment(BoundExpression expression, HashSet<LocalSymbol> states)
    {
        if (expression is BoundLocalAssignmentExpression local && IsCarrier(local.Local.Type))
            Set(states, local.Local, MayBeDefault(local.Right, states));
        else if (expression is BoundPatternAssignmentExpression assignment)
        {
            var inactive = MayBeDefault(assignment.Right, states);
            foreach (var designator in assignment.Pattern.GetDesignators())
                if (designator is BoundSingleVariableDesignator variable && IsCarrier(variable.Local.Type))
                    Set(states, variable.Local, inactive);
        }
    }

    private static HashSet<LocalSymbol>? ApplyLoop(BoundStatement body, HashSet<LocalSymbol> header,
        Transfers? parent, LabelSymbol? label, bool canSkip)
    {
        var exits = new Transfers(parent, label, null);
        // Back edges can only add possibly inactive locals to the loop entry.
        while (true)
        {
            exits.Continues = null;
            var end = Apply(body, Clone(header), exits);
            var back = Join(end, exits.Continues);
            if (back is null || back.IsSubsetOf(header))
                break;
            header.UnionWith(back);
        }
        return canSkip ? Join(header, exits.Breaks) : exits.Breaks;
    }

    private static HashSet<LocalSymbol>? ApplyTry(BoundTryStatement attempt, HashSet<LocalSymbol> states, Transfers? transfers)
    {
        var cleanup = attempt.FinallyBlock;
        var inner = cleanup is null || transfers is null ? transfers : new Transfers(transfers, null, cleanup);
        var joined = Apply(attempt.TryBlock, attempt.CatchClauses.IsEmpty ? states : Clone(states), inner);
        foreach (var handler in attempt.CatchClauses)
            joined = Join(joined, Apply(handler.Block, Clone(states), inner));
        return joined is not null && cleanup is not null ? Apply(cleanup, joined, transfers) : joined;
    }

    private sealed class Transfers(Transfers? parent, LabelSymbol? label, BoundBlockStatement? cleanup)
    {
        public HashSet<LocalSymbol>? Breaks { get; private set; }
        public HashSet<LocalSymbol>? Continues { get; set; }

        public void Record(HashSet<LocalSymbol> states, LabelSymbol? target, bool again)
        {
            if (cleanup is not null)
            {
                if (Apply(cleanup, states, parent) is { } after)
                    parent?.Record(after, target, again);
            }
            else if (target is not null && !SymbolEqualityComparer.Default.Equals(label, target))
                parent?.Record(states, target, again);
            else if (again)
                Continues = Join(Continues, states);
            else
                Breaks = Join(Breaks, states);
        }
    }

    private static HashSet<LocalSymbol>? Join(HashSet<LocalSymbol>? left, HashSet<LocalSymbol>? right)
    {
        if (left is null)
            return right;
        if (right is not null)
            left.UnionWith(right);
        return left;
    }

    private static void Set(HashSet<LocalSymbol> states, LocalSymbol local, bool inactive)
    {
        if (inactive)
            states.Add(local);
        else
            states.Remove(local);
    }

    private static HashSet<LocalSymbol> Clone(HashSet<LocalSymbol> states) => new(states, SymbolEqualityComparer.Default);

    private static bool IsCarrier(TypeSymbol? type) => type.TryGetUnion() is { TypeKind: TypeKind.Struct };
}
