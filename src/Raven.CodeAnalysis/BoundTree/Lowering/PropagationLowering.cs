using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class PropagationLowering
{
    internal static List<BoundStatement> Build(BoundLocalAccess operand, BoundExpression initializer,
        BoundLocalAccess output, MethodSymbol method, BoundBlockStatement failure,
        TypeSymbol unitType, BoundCatchClause? handler)
    {
        // An await outside a catch boundary must initialize the carrier at its declaration.
        // Otherwise async rewriting can hoist the uninitialized local.
        var statements = new List<BoundStatement>(4)
        {
            Declare(operand.Local, handler is null ? initializer : null)
        };
        if (handler is not null)
        {
            var assignment = new BoundAssignmentStatement(
                new BoundLocalAssignmentExpression(operand.Local, operand, initializer, unitType));
            statements.Add(new BoundTryStatement(
                new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(assignment)),
                ImmutableArray.Create(handler), null, BoundTryStatementKind.PropagateRewrite));
        }

        statements.Add(Declare(output.Local, null));
        statements.Add(new BoundIfStatement(Extract(method, operand, output),
            new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty), failure));
        return statements;
    }

    internal static BoundBlockStatement Failure(BoundLocalAccess operand, BoundLocalAccess residual,
        MethodSymbol method, BoundExpression result, TypeSymbol exceptionType)
    {
        var invalid = new BoundThrowStatement(
            new BoundDefaultValueExpression(exceptionType), compilerFailure: "Invalid propagation carrier");
        var branch = new BoundIfStatement(Extract(method, operand, residual),
            new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(new BoundReturnStatement(result))),
            new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(invalid)));
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(Declare(residual.Local, null), branch));
    }

    private static BoundLocalDeclarationStatement Declare(LocalSymbol local, BoundExpression? initializer)
        => new(ImmutableArray.Create(new BoundVariableDeclarator(local, initializer)));

    private static BoundInvocationExpression Extract(MethodSymbol method, BoundLocalAccess operand, BoundLocalAccess output)
    {
        var extension = method.IsExtensionMethod;
        return new BoundInvocationExpression(method, [new BoundAddressOfExpression(output)],
            extension ? null : operand, extension ? operand : null, requiresReceiverAddress: operand.Local.Type.IsValueType);
    }
}
