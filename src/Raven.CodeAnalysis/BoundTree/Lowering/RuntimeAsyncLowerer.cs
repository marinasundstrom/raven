using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface RuntimeAsyncServices : OperatorTypeProvider
{
    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);
}

internal sealed class RuntimeAsyncLowerer(RuntimeAsyncServices services, Symbol owner) : BoundTreeRewriter
{
    private readonly TypeSymbol _unitType = services.GetSpecialType(SpecialType.System_Unit);
    private int _awaiterOrdinal;
    private NamedTypeSymbol? _helpers;
    private MethodSymbol? _safeHelper;
    private MethodSymbol? _unsafeHelper;

    internal static BoundBlockStatement Rewrite(RuntimeAsyncServices services, Symbol owner, BoundBlockStatement body)
    {
        var rewriter = new RuntimeAsyncLowerer(services, owner);
        return (BoundBlockStatement)rewriter.VisitStatement(body)!;
    }

    public override BoundNode? VisitAwaitExpression(BoundAwaitExpression node)
    {
        var expression = VisitExpression(node.Expression) ?? node.Expression;
        if (DotNetRuntimeAsync.DirectAwaitParameter(expression.Type) is not null)
        {
            if (ReferenceEquals(expression, node.Expression))
                return node;

            return new BoundAwaitExpression(expression, node.ResultType, node.AwaiterType,
                node.GetAwaiterMethod, node.GetResultMethod, node.IsCompletedProperty);
        }

        var awaiter = new SourceLocalSymbol($"<runtimeAwaiter>__{_awaiterOrdinal++}", node.AwaiterType, true,
            owner, owner.ContainingType, owner.ContainingNamespace, [Location.None], [], isImplicitlyDeclared: true);
        var getAwaiter = new BoundInvocationExpression(node.GetAwaiterMethod, [], receiver: expression);
        var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(awaiter, getAwaiter)]);

        var completed = new BoundMemberAccessExpression(new BoundLocalAccess(awaiter), node.IsCompletedProperty);
        if (!BoundUnaryOperator.TryLookup(services, SyntaxKind.ExclamationToken, completed.Type!, out var logicalNot))
            throw new InvalidOperationException("Failed to bind the runtime-async IsCompleted guard.");

        var suspend = new BoundInvocationExpression(ResolveSuspensionHelper(node.AwaiterType), [new BoundLocalAccess(awaiter)]);
        var suspendIfIncomplete = new BoundIfStatement(new BoundUnaryExpression(logicalNot, completed),
            new BoundBlockStatement([new BoundExpressionStatement(suspend)]));
        var getResult = new BoundInvocationExpression(node.GetResultMethod, [],
            receiver: new BoundLocalAccess(awaiter), requiresReceiverAddress: node.AwaiterType.IsValueType);
        return new BoundBlockExpression([declaration, suspendIfIncomplete, new BoundExpressionStatement(getResult)],
            _unitType);
    }

    // Nested functions are lowered against their own symbol and async mode.
    public override BoundNode? VisitFunctionExpression(BoundFunctionExpression node) => node;

    private MethodSymbol ResolveSuspensionHelper(TypeSymbol awaiterType)
    {
        foreach (var contract in awaiterType.AllInterfaces)
        {
            if (contract.ToFullyQualifiedMetadataName() == "System.Runtime.CompilerServices.ICriticalNotifyCompletion")
                return (_unsafeHelper ??= FindHelper("UnsafeAwaitAwaiter")).Construct(awaiterType);
        }

        return (_safeHelper ??= FindHelper("AwaitAwaiter")).Construct(awaiterType);
    }

    private MethodSymbol FindHelper(string name)
    {
        _helpers ??= services.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncHelpers")
            ?? throw new InvalidOperationException("The target runtime does not expose AsyncHelpers.");
        return _helpers.GetMembers(name).OfType<MethodSymbol>().Single(static method =>
            method.IsStatic && method.Arity == 1 && method.Parameters.Length == 1);
    }
}
