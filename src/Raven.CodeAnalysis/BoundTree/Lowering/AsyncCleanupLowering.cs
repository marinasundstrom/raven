using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly struct AsyncCleanupLowering(UseLoweringServices services, TypeSymbol machine)
{
    internal BoundCatchClause Catch(LocalSymbol exception, FieldSymbol state, FieldSymbol builder,
        MethodSymbol? setException, ImmutableArray<FieldSymbol> resources)
    {
        var statements = new List<BoundStatement>(resources.Length + 3)
        {
            AsyncCompletionLowering.AssignState(machine, state, -2, services.UnitTypeSymbol)
        };
        AppendResources(statements, resources);
        if (setException is not null)
            statements.Add(Invoke(builder, setException, [new BoundLocalAccess(exception)]));
        statements.Add(new BoundReturnStatement(null));
        return new BoundCatchClause(exception.Type, exception, null, null, new BoundBlockStatement(statements));
    }

    internal BoundBlockStatement Cancel(FieldSymbol state, FieldSymbol builder, MethodSymbol setCancelled,
        ImmutableArray<FieldSymbol> resources)
    {
        var statements = new List<BoundStatement>(resources.Length + 3);
        AppendResources(statements, resources);
        statements.Add(AsyncCompletionLowering.AssignState(machine, state, -2, services.UnitTypeSymbol));
        statements.Add(Invoke(builder, setCancelled, []));
        statements.Add(new BoundReturnStatement(null));
        return new BoundBlockStatement(statements);
    }

    private BoundExpressionStatement Invoke(FieldSymbol builder, MethodSymbol method, BoundExpression[] arguments)
    {
        var receiver = new BoundMemberAccessExpression(new BoundSelfExpression(machine), builder);
        return new BoundExpressionStatement(new BoundInvocationExpression(method, arguments, receiver,
            requiresReceiverAddress: builder.Type.IsValueType));
    }

    internal void AppendResources(List<BoundStatement> statements, ImmutableArray<FieldSymbol> resources)
    {
        for (var i = resources.Length - 1; i >= 0; i--)
            AppendResource(statements, resources[i]);
    }

    internal void AppendResource(List<BoundStatement> statements, FieldSymbol resource)
    {
        var type = resource.Type;
        if (!UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, preferAsync: true,
            out var method, out var useAwait) || method is null)
            return;

        var self = new BoundSelfExpression(machine);
        var receiver = new BoundMemberAccessExpression(self, resource);
        var call = new BoundExpressionStatement(
            UseDisposalUtilities.CreateBlockingDisposeInvocationExpression(services, receiver, method, useAwait));
        var clear = new BoundAssignmentStatement(new BoundFieldAssignmentExpression(self, resource,
            new BoundDefaultValueExpression(type), services.UnitTypeSymbol, requiresReceiverAddress: machine.IsValueType));
        var block = new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(call, clear));
        if (type.IsReferenceType && BoundBinaryOperator.TryLookup(services, SyntaxKind.NotEqualsToken, type, type, out var notEquals))
        {
            var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
            statements.Add(new BoundIfStatement(new BoundBinaryExpression(receiver, notEquals, literal), block));
        }
        else
        {
            statements.Add(block);
        }
    }
}
