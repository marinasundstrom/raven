using System;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static bool IsExpressionWithoutDirectSymbol(ExpressionSyntax expression)
        => expression is PrefixOperatorExpressionSyntax { Kind: SyntaxKind.AwaitExpression };

    private static bool TryChoosePreferredCandidate(
        ImmutableArray<Symbol> candidates,
        string name,
        [NotNullWhen(true)] out Symbol? symbol)
    {
        symbol = null;

        if (candidates.IsDefaultOrEmpty)
            return false;

        foreach (var candidate in candidates)
        {
            if (string.Equals(candidate.Name, name, StringComparison.Ordinal))
            {
                symbol = candidate;
                return true;
            }
        }

        symbol = candidates[0];
        return symbol is not null;
    }

    internal bool TryGetInvocationTargetSymbolInfo(
        SyntaxNode node,
        out SymbolInfo info,
        CancellationToken cancellationToken = default)
    {
        var invocation = TryGetInvocationForSymbolInfoNode(node);
        if (invocation is null)
        {
            info = SymbolInfo.None;
            return false;
        }

        if (!TryGetInvocationTargetSymbolInfo(invocation, out info, cancellationToken))
            return false;

        // A candidate-only failure can come from a provisional callback body.
        // Resolve its enclosing context before treating that failure as final.
        if (info.Symbol is null && info.CandidateReason == CandidateReason.OverloadResolutionFailure &&
            TryRebindExpressionFromEnclosingFunctionContext(invocation, out var contextualInfo) &&
            contextualInfo.Symbol is MethodSymbol)
        {
            info = contextualInfo;
            CacheInvocationTargetSymbolInfo(invocation, info);
        }

        if (TryGetInvokedName(node, invocation) is { } invokedName &&
            info.Symbol is MethodSymbol { Name: "Invoke" } &&
            TryGetInvokedExpressionSymbolInfo(GetBoundNode(invocation), invokedName, out var invokedExpressionInfo))
        {
            info = invokedExpressionInfo;
        }

        return true;
    }

    internal bool TryGetInvocationTargetSymbolInfo(
        InvocationExpressionSyntax invocation,
        out SymbolInfo info,
        CancellationToken cancellationToken = default)
    {
        if (TryGetPipeInvocationSymbolInfo(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        // Check the pipeline first. Available lookup already caches a successful result.
        if (TryGetCachedSymbolInfo(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            return true;
        }

        if (TryGetAvailableInvocationSymbolInfo(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            return true;
        }

        if (TryGetCachedSymbolInfo(invocation.Expression, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        if (TryBindInterestRegion(invocation, out var regionBoundInvocation))
        {
            info = regionBoundInvocation.GetSymbolInfo();
            if (HasInvocationTargetSymbolInfo(info))
            {
                CacheInvocationTargetSymbolInfo(invocation, info);
                return true;
            }
        }

        if (TryGetBoundNodeForSemanticQuery(invocation, out var semanticQueryBoundNode) &&
            semanticQueryBoundNode is BoundExpression semanticQueryBoundExpression)
        {
            info = semanticQueryBoundExpression.GetSymbolInfo();
            if (HasInvocationTargetSymbolInfo(info))
            {
                CacheInvocationTargetSymbolInfo(invocation, info);
                return true;
            }
        }

        if (TryRebindInvocationAfterRefreshingFunctionArguments(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        if (TryResolveInvocationOperatorFromReceiver(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        if (TryBindExactSymbol(invocation, out info) &&
            HasInvocationTargetSymbolInfo(info))
        {
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        if (GetBoundNode(invocation) is BoundInvocationExpression boundInvocation)
        {
            info = new SymbolInfo(boundInvocation.Method);
            CacheInvocationTargetSymbolInfo(invocation, info);
            return true;
        }

        cancellationToken.ThrowIfCancellationRequested();
        info = SymbolInfo.None;
        return false;
    }

    private bool TryGetPipeInvocationSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        var invocation = TryGetInvocationForSymbolInfoNode(node);
        if (invocation is null)
            return false;

        if (invocation.Parent is not InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken
            } pipeExpression ||
            !IsSameSyntaxNode(pipeExpression.Right, invocation))
        {
            return false;
        }

        if (TryGetCachedBoundNode(pipeExpression) is BoundInvocationExpression cachedBoundPipe)
        {
            info = cachedBoundPipe.GetSymbolInfo();
            return HasSymbolInfo(info);
        }

        if (TryGetAvailableInvocationSymbolInfo(invocation, out info) &&
            HasSymbolInfo(info))
        {
            StorePipeExpressionTypeMapping(pipeExpression, info);
            return true;
        }

        var binderInfo = GetBinderForIncrementalSemanticQuery(pipeExpression).BindSymbol(pipeExpression);
        if (HasSymbolInfo(binderInfo))
        {
            info = binderInfo;
            StorePipeExpressionTypeMapping(pipeExpression, info);
            return true;
        }

        if (GetBoundNode(pipeExpression) is not BoundInvocationExpression boundPipe)
            return false;

        info = boundPipe.GetSymbolInfo();
        StorePipeExpressionTypeMapping(pipeExpression, info);
        return HasSymbolInfo(info);
    }

    private void StorePipeExpressionTypeMapping(InfixOperatorExpressionSyntax pipeExpression, SymbolInfo info)
    {
        if (info.Symbol is not MethodSymbol method)
        {
            return;
        }

        var returnType = GetInvocationReturnType(method);
        if (TryGetAvailableTypeInfo(pipeExpression.Left, out var receiverTypeInfo) &&
            (receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType) is { TypeKind: not TypeKind.Error } receiverType)
        {
            returnType = GetAvailablePipeInvocationReturnType(method, receiverType) ?? returnType;
        }

        if (!IsUsefulAvailableExpressionType(returnType))
            return;

        StoreTypeMapping(
            pipeExpression,
            new TypeInfo(returnType, returnType, ComputeConversion(returnType, returnType)));
    }

    private bool TryBindExactSymbol(SyntaxNode node, out SymbolInfo info)
    {
        var binder = GetBinderForIncrementalSemanticQuery(node);
        info = binder.BindReferencedSymbol(node);
        return HasSymbolInfo(info);
    }

    private bool TryResolveMemberAccessFromVisibleReceiver(
        MemberAccessExpressionSyntax memberAccess,
        IdentifierNameSyntax memberName,
        out SymbolInfo info)
    {
        info = default;

        var receiverSymbol = TryLookupVisibleValueSymbol(memberAccess.Expression);
        var receiverType = GetTypeFromSymbol(receiverSymbol);
        if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
            return false;

        var members = receiverType.GetMembers(memberName.Identifier.ValueText)
            .Where(static member => member.CanBeReferencedByName &&
                member is FieldSymbol or PropertySymbol or EventSymbol or MethodSymbol)
            .ToImmutableArray();

        if (members.IsDefaultOrEmpty)
            return false;

        var selected = members.Length == 1
            ? members[0]
            : members.FirstOrDefault(static member => member is PropertySymbol or FieldSymbol or EventSymbol);

        info = selected is not null
            ? new SymbolInfo(selected, members)
            : new SymbolInfo(CandidateReason.MemberGroup, members);
        return true;
    }

    private bool TryRebindInvocationAfterRefreshingFunctionArguments(
        InvocationExpressionSyntax invocation,
        out SymbolInfo info)
    {
        info = default;

        var refreshedAnyFunction = false;
        foreach (var argument in invocation.ArgumentList.Arguments)
        {
            foreach (var node in argument.Expression.DescendantNodesAndSelf())
            {
                if (node is FunctionExpressionSyntax function && TryGetFunctionExpressionSymbol(function, out _))
                    refreshedAnyFunction = true;
            }
        }

        if (!refreshedAnyFunction)
            return false;

        if (TryGetContextualBindingRoot(invocation, out var contextualRoot) &&
            !ReferenceEquals(contextualRoot, invocation))
        {
            ClearCachedSemanticState(contextualRoot);
            var reboundRoot = BindContextualRootForSemanticQuery(contextualRoot);
            if (TryFindBoundNodeBySyntax(reboundRoot, invocation, out var reboundNode) &&
                reboundNode is BoundExpression reboundExpression)
            {
                var reboundInfo = reboundExpression.GetSymbolInfo();
                if (HasSymbolInfo(reboundInfo))
                {
                    info = reboundInfo;
                    return true;
                }
            }
        }

        ClearCachedSemanticState(invocation);
        var refreshedInvocation = GetBoundNode(invocation);
        var refreshedInfo = refreshedInvocation.GetSymbolInfo();
        if (HasSymbolInfo(refreshedInfo))
        {
            info = refreshedInfo;
            return true;
        }

        return false;
    }

    private bool TryRebindExpressionFromEnclosingFunctionContext(
        ExpressionSyntax expression,
        out SymbolInfo info)
    {
        info = default;

        if (!TryGetEnclosingFunctionExpression(expression, out var enclosingFunctionExpression))
            return false;

        var rebindRoot = GetFunctionExpressionRebindRoot(enclosingFunctionExpression);
        if (!_functionExpressionRebindInProgress.TryAdd(rebindRoot, 0))
            return false;

        try
        {
            ClearCachedSemanticState(rebindRoot);

            var reboundRoot = BindContextualRootForSemanticQuery(rebindRoot);
            if (!TryFindBoundNodeBySyntax(reboundRoot, expression, out var reboundNode) ||
                reboundNode is not BoundExpression reboundExpression)
            {
                return false;
            }

            var reboundInfo = reboundExpression.GetSymbolInfo();
            if (!HasSymbolInfo(reboundInfo))
                return false;

            info = reboundInfo;
            return true;
        }
        finally
        {
            _functionExpressionRebindInProgress.TryRemove(rebindRoot, out _);
        }
    }

    private bool TryLookupPipelineInvocationSymbol(
        InvocationExpressionSyntax invocation,
        string methodName,
        out SymbolInfo info)
        => TryGetPipeInvocationSymbolInfo(invocation, out info) &&
           info.Symbol is MethodSymbol method &&
           string.Equals(method.Name, methodName, StringComparison.Ordinal);
}
