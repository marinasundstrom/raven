using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal interface AwaitLoopLoweringServices
{
    TypeSymbol UnitType { get; }
    TypeSymbol BooleanType { get; }
    LocalSymbol Enumerator(TypeSymbol type);
    bool IsCancellationToken(ParameterSymbol parameter);
    BoundExpression Await(BoundExpression operand);
    BoundExpression Convert(BoundExpression value, TypeSymbol type);
}

internal sealed class AwaitLoopLowering(AwaitLoopLoweringServices services) : BoundTreeRewriter
{
    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;

    public override BoundNode? VisitLabeledStatement(BoundLabeledStatement node)
    {
        BoundStatement current = node;
        while (current is BoundLabeledStatement labeled)
            current = labeled.Statement;
        return current is BoundForStatement loop && CanExpand(loop)
            ? Expand(loop, node)
            : base.VisitLabeledStatement(node);
    }

    public override BoundNode? VisitForStatement(BoundForStatement node) =>
        CanExpand(node) ? Expand(node, null) : base.VisitForStatement(node);

    private static bool CanExpand(BoundForStatement node) =>
        node.Iteration is
        {
            Kind: ForIterationKind.Async, GetEnumeratorMethod: { } get,
            MoveNextAsyncMethod: not null, CurrentGetter: not null
        } &&
        (!get.IsExtensionMethod || get.Parameters.Length != 0);

    private BoundStatement Expand(BoundForStatement node, BoundLabeledStatement? labels)
    {
        var iteration = node.Iteration;
        var get = iteration.GetEnumeratorMethod!;
        var collection = VisitExpression(node.Collection)!;
        var acquisition = Acquire(get, collection, iteration);
        var body = VisitStatement(node.Body)!;
        var iterator = services.Enumerator(get.ReturnType);
        var receiver = new BoundLocalAccess(iterator);
        var address = iterator.Type.IsValueType;
        var advance = new BoundInvocationExpression(iteration.MoveNextAsyncMethod!, [], receiver, requiresReceiverAddress: address);
        var condition = services.Convert(services.Await(advance), services.BooleanType);
        var statements = new List<BoundStatement>(3);
        BoundBlockStatement loopBody;
        if (node.Local is { } item)
        {
            statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(item, null)]));
            var current = new BoundInvocationExpression(iteration.CurrentGetter!, [], receiver, requiresReceiverAddress: address);
            var assignment = new BoundLocalAssignmentExpression(item, new BoundLocalAccess(item),
                services.Convert(current, item.Type), services.UnitType);
            loopBody = new BoundBlockStatement([new BoundAssignmentStatement(assignment), body]);
        }
        else
        {
            loopBody = new BoundBlockStatement([body]);
        }

        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(iterator, acquisition)]));
        // Labels name the iteration loop, never acquisition or cleanup.
        var loop = new BoundBlockStatement([WithLabels(labels, new BoundWhileStatement(condition, loopBody))]);
        if (iteration.DisposeAsyncMethod is { } dispose)
        {
            var call = new BoundInvocationExpression(dispose, [], receiver, requiresReceiverAddress: address);
            var cleanup = new BoundBlockStatement([new BoundExpressionStatement(services.Await(call))]);
            statements.Add(new BoundTryStatement(loop, [], cleanup));
        }
        else
        {
            statements.Add(loop);
        }
        return new BoundBlockStatement(statements);
    }

    private static BoundStatement WithLabels(BoundLabeledStatement? labels, BoundStatement loop)
    {
        if (labels is null)
            return loop;
        var stack = new Stack<LabelSymbol>();
        while (labels is not null)
        {
            stack.Push(labels.Label);
            labels = labels.Statement as BoundLabeledStatement;
        }
        foreach (var label in stack)
            loop = new BoundLabeledStatement(label, loop);
        return loop;
    }

    private BoundInvocationExpression Acquire(MethodSymbol get, BoundExpression collection, ForIterationInfo iteration)
    {
        var token = iteration.CancellationToken;
        var defaults = iteration.FactoryArguments;
        var parameters = get.Parameters;
        var extension = get.IsExtensionMethod;
        var bound = !defaults.IsDefault && defaults.Length == parameters.Length;
        if (bound && !extension && token is null)
            return new BoundInvocationExpression(get, defaults, receiver: collection);

        var arguments = parameters.Length == 0 ? System.Array.Empty<BoundExpression>() : new BoundExpression[parameters.Length];
        if (extension)
            arguments[0] = collection;
        for (var i = extension ? 1 : 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            arguments[i] = token is not null && services.IsCancellationToken(parameter)
                ? VisitExpression(token)!
                : bound ? defaults[i] : new BoundDefaultValueExpression(parameter.Type);
        }
        return extension
            ? new BoundInvocationExpression(get, arguments, extensionReceiver: collection)
            : new BoundInvocationExpression(get, arguments, receiver: collection);
    }
}
