using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal readonly struct WithExpressionLowering(
    BoundTreeRewriter visitor, ObjectCreationLoweringServices services, TypeSymbol errorType)
{
    internal BoundExpression Lower(BoundWithExpression node)
    {
        // Binding retains the with node for semantic queries even when no method was selected.
        if (node.Strategy is BoundWithStrategyKind.UpdateMethod or BoundWithStrategyKind.WithMethod && node.Method is null)
            return new BoundErrorExpression(errorType, reason: node.Reason);

        var statements = new List<BoundStatement>(node.Assignments.Length + 3);
        var receiver = Store("withReceiver", visitor.VisitExpression(node.Receiver)!, statements);
        var result = node.Strategy switch
        {
            BoundWithStrategyKind.UpdateMethod or BoundWithStrategyKind.WithMethod =>
                Convention(node, node.Method!, receiver, statements),
            BoundWithStrategyKind.WithMemberMethods => MemberCalls(node, receiver),
            BoundWithStrategyKind.RecordClone or BoundWithStrategyKind.Clone => Clone(node, receiver, statements),
            _ => new BoundErrorExpression(errorType, reason: BoundExpressionReason.UnsupportedOperation)
        };
        statements.Add(new BoundExpressionStatement(result));
        return new BoundBlockExpression(statements, services.UnitType);
    }

    private BoundLocalAccess Store(string name, BoundExpression value, List<BoundStatement> statements)
    {
        var local = services.Temporary(name, value.Type ?? errorType, true);
        statements.Add(new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, value)]));
        return new BoundLocalAccess(local);
    }

    private BoundExpression Convention(BoundWithExpression node, MethodSymbol method, BoundLocalAccess receiver,
        List<BoundStatement> statements)
    {
        // Evaluate in source order before mapping values to parameter order.
        var values = new Dictionary<Symbol, BoundLocalAccess>(node.Assignments.Length, SymbolEqualityComparer.Default);
        foreach (var assignment in node.Assignments)
            values[assignment.Member] = Store("withValue", visitor.VisitExpression(assignment.Value)!, statements);

        var parameters = method.Parameters;
        var arguments = new BoundExpression[parameters.Length];
        for (var i = 0; i < arguments.Length; i++)
        {
            var member = node.ParameterMembers[i];
            BoundExpression value = values.TryGetValue(member, out var stored)
                ? stored
                : new BoundMemberAccessExpression(receiver, member);
            arguments[i] = services.ConvertValue(value, parameters[i].Type);
        }
        return new BoundInvocationExpression(method, arguments, receiver);
    }

    private BoundExpression MemberCalls(BoundWithExpression node, BoundExpression receiver)
    {
        var current = receiver;
        for (var i = 0; i < node.Assignments.Length; i++)
        {
            var method = node.MemberMethods[i];
            var value = visitor.VisitExpression(node.Assignments[i].Value)!;
            current = new BoundInvocationExpression(method, [services.ConvertValue(value, method.Parameters[0].Type)], current);
        }
        return current;
    }

    private BoundExpression Clone(BoundWithExpression node, BoundLocalAccess receiver, List<BoundStatement> statements)
    {
        // Storing a value receiver already made the independent shallow copy.
        var copy = receiver;
        var type = receiver.Local.Type;
        if (!type.IsValueType)
        {
            BoundExpression clone;
            if (node.CopyConstructor is { } constructor)
                clone = new BoundObjectCreationExpression(constructor, [receiver]);
            else if (node.CloneMethod is { } method)
                clone = new BoundInvocationExpression(method, [], receiver);
            else
                return new BoundErrorExpression(errorType, reason: BoundExpressionReason.UnsupportedOperation);

            if (node.Strategy == BoundWithStrategyKind.RecordClone)
                clone = services.ConvertValue(clone, type);
            copy = Store("withClone", clone, statements);
        }

        foreach (var assignment in node.Assignments)
        {
            var value = visitor.VisitExpression(assignment.Value)!;
            BoundExpression write = assignment.Member switch
            {
                PropertySymbol property => new BoundPropertyAssignmentExpression(copy, property, copy,
                    services.ConvertValue(value, property.Type), services.UnitType),
                FieldSymbol field => new BoundFieldAssignmentExpression(copy, field,
                    services.ConvertValue(value, field.Type), services.UnitType),
                _ => value
            };
            statements.Add(new BoundExpressionStatement(write));
        }
        return copy;
    }
}
