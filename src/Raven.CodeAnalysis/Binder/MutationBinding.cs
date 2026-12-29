using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface MutationBindingServices
{
    TypeSymbol NullType { get; }
    TypeSymbol BooleanType { get; }
    LocalSymbol CreateLocation(TypeSymbol type, SyntaxNode syntax);
}

internal sealed class MutationBinding : BoundTreeRewriter
{
    private readonly List<BoundStatement> _statements;
    private readonly Dictionary<BoundNode, BoundExpression> _replacements = new(ReferenceEqualityComparer.Instance);
    private readonly MutationBindingServices _services;
    private readonly SyntaxNode _syntax;

    private MutationBinding(MutationBindingServices services, SyntaxNode syntax, List<BoundStatement>? captures)
    {
        _services = services;
        _syntax = syntax;
        _statements = captures ?? [];
    }

    internal static BoundExpression? GetTarget(BoundAssignmentExpression assignment)
        => assignment switch
        {
            BoundFieldAssignmentExpression field => new BoundFieldAccess(field.Receiver, field.Field),
            BoundPropertyAssignmentExpression property => new BoundMemberAccessExpression(property.Receiver, property.Property),
            _ => assignment.Left
        };

    internal static BoundAssignmentExpression CaptureAssignment(MutationBindingServices services,
        BoundAssignmentExpression assignment, SyntaxNode syntax, List<BoundStatement> captures)
        => (BoundAssignmentExpression)StabilizeCore(services, assignment, GetTarget(assignment), syntax, captures);

    internal static BoundExpression Stabilize(MutationBindingServices services, BoundExpression result,
        BoundExpression? target, SyntaxNode syntax)
        => StabilizeCore(services, result, target, syntax, null);

    private static BoundExpression StabilizeCore(MutationBindingServices services, BoundExpression result,
        BoundExpression? target, SyntaxNode syntax, List<BoundStatement>? captures)
    {
        // Keep self direct so constructors can initialize readonly fields without an alias.
        if (result is BoundErrorExpression || target is not (BoundArrayAccessExpression or BoundIndexerAccessExpression
            or BoundFieldAccess { Receiver: not (null or BoundSelfExpression) }
            or BoundMemberAccessExpression { Receiver: not (null or BoundSelfExpression) }))
            return result;

        var binding = new MutationBinding(services, syntax, captures);
        binding.Storage(target);
        if (binding._replacements.Count == 0)
            return result;

        var rewritten = (BoundExpression)binding.Visit(result)!;
        if (captures is not null)
            return rewritten;

        binding._statements.Add(new BoundExpressionStatement(rewritten));
        return new BoundBlockExpression(binding._statements, result.Type!);
    }

    internal static BoundAssignmentExpression ReplaceValue(BoundAssignmentExpression assignment, BoundExpression value)
        => (BoundAssignmentExpression)new ValueRewriter(assignment.Right, value).Visit(assignment)!;

    private sealed class ValueRewriter(BoundExpression original, BoundExpression value) : BoundTreeRewriter
    {
        public override BoundNode? Visit(BoundNode? node)
            => ReferenceEquals(node, original) ? value : base.Visit(node);
    }

    public override BoundNode? Visit(BoundNode? node)
        => node is not null && _replacements.TryGetValue(node, out var replacement) ? replacement : base.Visit(node);

    private void Capture(BoundExpression value)
    {
        if (_replacements.ContainsKey(value))
            return;

        var local = _services.CreateLocation(value.Type!, _syntax);
        _statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        var captured = new BoundLocalAccess(local);
        _replacements.Add(value, BoundReceiverFacts.IsBaseReceiver(value)
            ? new BoundBaseExpression(value.Type!, value.Reason, captured)
            : captured);
    }

    // Capture reference receivers, but recurse through value storage instead of copying it.
    private void Receiver(BoundExpression? receiver)
    {
        if (receiver is null or BoundTypeExpression)
            return;
        if (receiver.Type!.IsReferenceType)
            Capture(receiver);
        else
            Storage(receiver);
    }

    private void Storage(BoundExpression storage)
    {
        switch (storage)
        {
            case BoundArrayAccessExpression array:
                Capture(array.Receiver);
                foreach (var index in array.Indices)
                    Capture(index);
                break;
            case BoundIndexerAccessExpression indexer when indexer.Captures.Any():
                _statements.AddRange(indexer.Captures);
                _replacements[indexer] = new BoundIndexerAccessExpression(indexer.Receiver, indexer.Arguments, indexer.Indexer);
                break;
            case BoundIndexerAccessExpression indexer:
                Receiver(indexer.Receiver);
                foreach (var argument in indexer.Arguments)
                    Capture(argument);
                break;
            case BoundFieldAccess field:
                Receiver(field.Receiver);
                break;
            case BoundMemberAccessExpression member:
                Receiver(member.Receiver);
                break;
        }
    }

    internal static BoundExpression GuardNullCoalescingAssignment(MutationBindingServices services, BoundExpression expression, SyntaxNode syntax)
    {
        // Only walk the assignment scaffolding produced by binding. Receiver
        // initializers and user RHS expressions have already been bound and must
        // not be interpreted as additional coalescing assignments.
        BoundStatement GuardStatement(BoundStatement statement) => statement switch
        {
            BoundExpressionStatement value => new BoundExpressionStatement(GuardNullCoalescingAssignment(services, value.Expression, syntax)),
            BoundIfStatement conditional => new BoundIfStatement(conditional.Condition,
                GuardStatement(conditional.ThenNode),
                conditional.ElseNode is null ? null : GuardStatement(conditional.ElseNode)),
            _ => statement
        };

        if (expression is BoundBlockExpression block)
            return new BoundBlockExpression(block.Statements.Select(GuardStatement), block.UnitType,
                block.LocalsToDispose, block.IntroduceILScope);

        if (expression is not BoundAssignmentExpression assignment)
            return expression;
        if (assignment.Right is BoundErrorExpression)
            return assignment.Right;

        var target = assignment switch
        {
            // A parameter access already reads through a ref/out slot. Adding
            // a dereference here would load through the resulting value again.
            BoundByRefAssignmentExpression { Reference: BoundParameterAccess parameter } when parameter.Parameter.IsByRefParameter => parameter,
            BoundByRefAssignmentExpression byRef => new BoundDereferenceExpression(byRef.Reference, byRef.ElementType),
            _ => GetTarget(assignment)!
        };
        // A null pattern uses identity/HasValue semantics, never overloaded ==.
        var nullValue = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, services.NullType);
        var condition = new BoundIsPatternExpression(target, new BoundConstantPattern(nullValue),
            services.BooleanType);
        var guarded = new BoundBlockExpression([
            new BoundIfStatement(condition, new BoundExpressionStatement(assignment))
        ], assignment.UnitType);
        return Stabilize(services, guarded, target, syntax);
    }
}
