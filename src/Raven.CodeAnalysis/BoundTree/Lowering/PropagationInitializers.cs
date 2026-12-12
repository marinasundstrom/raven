using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal interface PropagationInitializerServices : PropagationServices
{
    TypeSymbol UnitType { get; }
    PropagateLowering? RewritePropagation(BoundPropagateExpression node);
}

// Keep residual returns at statement boundaries, with no preceding operands on the stack.
internal readonly struct PropagationInitializers(BoundTreeRewriter visitor, PropagationInitializerServices services)
{
    internal PropagateLowering? Rewrite(BoundExpression? expression)
    {
        switch (expression)
        {
            case BoundPropagateExpression node:
                return services.RewritePropagation(node);
            case BoundParenthesizedExpression group:
                return Rewrite(group.Expression);
            case BoundConversionExpression conversion:
                return Rewrite(conversion.Expression)?.WithConversion(conversion);
            case BoundIsPatternExpression pattern:
                var matched = Rewrite(pattern.Expression);
                return matched is null ? null : new PropagateLowering(matched.Statements, pattern.Update(
                    matched.SuccessExpression, pattern.Pattern, pattern.BooleanType, pattern.Reason));
            case BoundInvocationExpression call:
                return Call(call);
            case BoundBlockExpression block when block.LocalsToDispose.IsEmpty:
                return Block(block);
            case BoundIfExpression { ElseBranch: { } alternate } conditional:
                return Conditional(conditional, alternate);
            case BoundBinaryExpression binary:
                return Binary(binary);
            default:
                return null;
        }
    }

    private PropagateLowering? Call(BoundInvocationExpression call)
    {
        // Address-taking receivers and ref arguments require location-preserving lowering.
        if (call.IsConditionallyOmitted || call.RequiresReceiverAddress || call.ExtensionReceiver is not null ||
            call.Receiver is { } target && target.Type?.IsReferenceType != true)
            return null;

        foreach (var parameter in call.Method.Parameters)
        {
            if (parameter.RefKind != RefKind.None)
                return null;
        }

        var receiver = Rewrite(call.Receiver);
        var arguments = call.Arguments as IReadOnlyList<BoundExpression> ?? call.Arguments.ToArray();
        // Delay allocating spill storage until the first propagation. Earlier values
        // still need to be evaluated before that argument can return a residual.
        var first = 0;
        PropagateLowering? found = null;
        if (receiver is null)
        {
            while (first < arguments.Count)
            {
                found = Rewrite(arguments[first]);
                if (found is not null)
                    break;
                first++;
            }
            if (found is null)
                return null;
        }

        var statements = new List<BoundStatement>();
        var instance = call.Receiver is null ? null : Spill(statements, call.Receiver, receiver);
        var values = new BoundExpression[arguments.Count];
        for (var i = 0; i < arguments.Count; i++)
        {
            var argument = arguments[i];
            var lowering = receiver is not null || i > first ? Rewrite(argument) : i == first ? found : null;
            values[i] = Spill(statements, argument, lowering);
        }
        return new PropagateLowering(statements, call.Update(call.Method, values, instance, null, false, false));
    }

    private BoundLocalAccess Spill(List<BoundStatement> statements, BoundExpression original, PropagateLowering? lowering)
    {
        if (lowering is not null)
            statements.AddRange(lowering.Statements);
        var value = Value(original, lowering);
        var local = services.CreateLocal("propagateArgument", value.Type!, false);
        statements.Add(Declare(local, value));
        return new BoundLocalAccess(local);
    }

    private PropagateLowering? Block(BoundBlockExpression block)
    {
        var items = block.Statements.ToImmutableArray();
        if (items.IsEmpty || items[^1] is not BoundExpressionStatement last)
            return null;
        foreach (var item in items)
        {
            if (item is BoundLocalDeclarationStatement { IsUsing: true })
                return null;
        }

        var tail = Rewrite(last.Expression);
        if (tail is null || items.Length == 1)
            return tail;

        var prefix = (BoundBlockStatement)visitor.VisitBlockStatement(new BoundBlockStatement(items.RemoveAt(items.Length - 1)))!;
        var expanded = prefix.Statements.ToList();
        expanded.AddRange(tail.Statements);
        return new PropagateLowering(expanded, tail.SuccessExpression);
    }

    private PropagateLowering? Conditional(BoundIfExpression node, BoundExpression alternate)
    {
        var positive = Rewrite(node.ThenBranch);
        var negative = Rewrite(alternate);
        if (positive is null && negative is null)
            return null;

        var result = services.CreateLocal("propagateConditional", node.Type!, true);
        var branch = new BoundIfStatement(visitor.VisitExpression(node.Condition) ?? node.Condition,
            Assign(result, node.ThenBranch, positive, true), Assign(result, alternate, negative, true));
        return new PropagateLowering([Declare(result, null), branch], new BoundLocalAccess(result));
    }

    private PropagateLowering? Binary(BoundBinaryExpression binary)
    {
        var left = Rewrite(binary.Left);
        var right = Rewrite(binary.Right);
        if (left is null && right is null)
            return null;

        var statements = left?.Statements ?? [];
        var value = Value(binary.Left, left);
        var kind = binary.Operator.OperatorKind;
        if (kind is BinaryOperatorKind.LogicalAnd or BinaryOperatorKind.LogicalOr)
        {
            var result = services.CreateLocal("propagateCondition", binary.Type!, true);
            statements.Add(Declare(result, value));
            var selected = Assign(result, binary.Right, right, false);
            var empty = new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty);
            var isAnd = kind == BinaryOperatorKind.LogicalAnd;
            statements.Add(new BoundIfStatement(new BoundLocalAccess(result),
                isAnd ? selected : empty, isAnd ? empty : selected));
            return new PropagateLowering(statements, new BoundLocalAccess(result));
        }

        // Even a local read must precede the right operand, which can mutate it.
        var snapshot = services.CreateLocal("propagateLeft", value.Type!, false);
        statements.Add(Declare(snapshot, value));
        if (right is not null)
            statements.AddRange(right.Statements);
        return new PropagateLowering(statements, binary.Update(new BoundLocalAccess(snapshot),
            binary.Operator, Value(binary.Right, right)));
    }

    private BoundBlockStatement Assign(LocalSymbol result, BoundExpression original, PropagateLowering? lowering, bool convert)
    {
        var statements = lowering?.Statements ?? [];
        var value = Value(original, lowering);
        if (convert)
            value = services.ConvertIfNeeded(value, result.Type);
        statements.Add(new BoundAssignmentStatement(new BoundLocalAssignmentExpression(
            result, new BoundLocalAccess(result), value, services.UnitType)));
        return new BoundBlockStatement(statements);
    }

    private BoundExpression Value(BoundExpression original, PropagateLowering? lowering)
        => lowering?.SuccessExpression ?? visitor.VisitExpression(original) ?? original;

    private static BoundLocalDeclarationStatement Declare(LocalSymbol local, BoundExpression? value)
        => new(ImmutableArray.Create(new BoundVariableDeclarator(local, value)));
}
