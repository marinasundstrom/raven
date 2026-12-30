using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ConditionalChainServices
{
    private BoundExpression BindConditionalAccessExpression(ConditionalAccessExpressionSyntax syntax)
    {
        var receiver = BindExpressionAllowingEvent(syntax.Expression);
        return ApplyConditionalCallPolicy(ConditionalAccessBinding.Bind(this, _diagnostics, syntax, receiver), syntax);
    }

    NamedTypeSymbol? ConditionalAccessServices.CommonResultError(NamedTypeSymbol carrier, TypeSymbol left, TypeSymbol right) =>
        Compilation.CommonResultError(carrier, left, right);

    BoundExpression ConditionalAccessServices.BindContinuation(ExpressionSyntax syntax, BoundExpression receiver, TypeSymbol? lookup)
        => ConditionalChainBinding.Bind(this, _diagnostics, syntax, receiver, lookup);

    BoundExpression ConditionalAccessServices.EventReceiver(EventSymbol symbol, BoundMemberAccessExpression access, ExpressionSyntax syntax)
        => InvocationCalleeBinding.EventReceiver(this, symbol, access, syntax);

    BoundExpression ConditionalChainServices.Member(BoundExpression receiver, SimpleNameSyntax name,
        bool preferMethods, bool conditional, TypeSymbol? lookup)
        => BindMemberAccessOnReceiver(receiver, name, preferMethods, allowEventAccess: !preferMethods,
            suppressNullWarning: conditional, receiverTypeForLookup: lookup, forceExtensionReceiver: conditional);

    BoundExpression ConditionalChainServices.Pointer(BoundExpression receiver, MemberAccessExpressionSyntax member, bool preferMethods)
        => MemberReceiverBinding.Pointer(this, member, preferMethods, !preferMethods, receiver);

    BoundExpression ConditionalChainServices.Element(BoundExpression receiver, BracketedArgumentListSyntax arguments,
        ExpressionSyntax syntax, bool conditional)
        => BindElementAccessExpression(receiver, arguments, syntax, suppressNullWarning: conditional);

    BoundExpression ConditionalChainServices.Invoke(BoundExpression target, InvocationExpressionSyntax syntax)
        => target is BoundMethodGroupExpression methods
            ? BindInvocationOnMethodGroup(methods, syntax)
            : DispatchInvocation(target, "Invoke", syntax);

    void ConditionalChainServices.Cache(ExpressionSyntax syntax, BoundExpression result)
        => CacheBoundNode(syntax, result);

    BoundExpression ConditionalChainServices.HasValue(BoundExpression receiver)
        => CreateNullableHasValueCondition(receiver);

    BoundExpression ConditionalChainServices.Assign(BoundExpression target, ExpressionSyntax right, SyntaxNode node,
        ConditionalAccessExpressionSyntax left, SyntaxKind op)
        => new AssignmentBinding(this, this, _diagnostics).BoundTarget(target, right, node, left, op);

    private BoundExpression CreateNullableHasValueCondition(BoundExpression nullableOperand)
    {
        var nullableType = nullableOperand.Type;
        if (nullableType is null)
            return ErrorExpression(reason: BoundExpressionReason.NotFound);

        if (nullableType.TryGetUnion() is { TypeKind: TypeKind.Struct } &&
            nullableType is NamedTypeSymbol namedUnionType)
        {
            foreach (var member in namedUnionType.GetMembers("HasValue"))
            {
                if (member is PropertySymbol { GetMethod: { } getter } property &&
                    SymbolEqualityComparer.Default.Equals(property.ContainingType, namedUnionType))
                {
                    return new BoundInvocationExpression(getter, Array.Empty<BoundExpression>(), nullableOperand,
                        requiresReceiverAddress: true);
                }
            }
        }

        var nullLiteral = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, nullableType);
        if (!BoundBinaryOperator.TryLookup(Compilation, SyntaxKind.NotEqualsToken, nullableType, nullableType, out var notEquals))
            return ErrorExpression(reason: BoundExpressionReason.NotFound);

        return new BoundBinaryExpression(nullableOperand, notEquals, nullLiteral);
    }
}
