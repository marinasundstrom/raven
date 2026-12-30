using System.Threading;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    /// <summary>
    /// Gets symbol information about a syntax node.
    /// </summary>
    public SymbolInfo GetSymbolInfo(SyntaxNode node, CancellationToken cancellationToken = default)
    {
        ValidateSyntaxNode(node, nameof(node));

        using var semanticAccess = EnterSemanticAccess(cancellationToken);
        using var semanticQueryBinding = EnterSemanticQueryBinding();
        Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoQuery();

        if (TryGetContextualSymbolInfo(node, cancellationToken, out var contextualInfo))
            return contextualInfo;

        if (TryGetSymbolBeforeBinding(node, out var earlyInfo))
            return earlyInfo;

        var info = BindSymbolForQuery(node, cancellationToken);
        if (node is ExpressionSyntax expression &&
            TryBindTargetTypedMethodGroup(expression, info, out var selected))
            info = selected;

        CacheProjectedSymbolAndDescriptor(node, info, out var projected);
        return projected;
    }

    private SymbolInfo BindSymbolForQuery(SyntaxNode node, CancellationToken cancellationToken)
    {
        switch (node)
        {
            case SimpleNameSyntax { Parent: InvocationExpressionSyntax call } name when IsSameSyntaxNode(call.Expression, name):
                var invoked = BindInvokedName(name, call);
                return !HasSymbolInfo(invoked) && TryLookupPipelineInvocationSymbol(call, name.Identifier.ValueText, out var pipeline)
                    ? pipeline
                    : invoked;
            case IdentifierNameSyntax { Parent: MemberAccessExpressionSyntax access } member when IsSameSyntaxNode(access.Name, member):
                return BindMemberName(member, access, cancellationToken);
            case IdentifierNameSyntax { Parent: MemberAccessExpressionSyntax access } receiver when IsSameSyntaxNode(access.Expression, receiver):
                return BindReceiverName(receiver, access);
            case IdentifierNameSyntax { Parent: MemberBindingExpressionSyntax binding } member when IsSameSyntaxNode(binding.Name, member):
                if (TryGetMemberBindingTargetMemberSymbolInfo(binding, out var target) ||
                    TryBindExactSymbol(member, out target) ||
                    TryBindExactSymbol(binding, out target))
                    return target;

                return GetQueryExpression(binding)?.GetSymbolInfo() ?? SymbolInfo.None;
            case IdentifierNameSyntax { Parent: WithAssignmentSyntax assignment } member when
                IsSameSyntaxNode(assignment.Name, member) && TryGetWithAssignmentMemberSymbolInfo(assignment, out var assigned):
                return assigned;
            case IdentifierNameSyntax { Parent: NameColonSyntax { Parent: ArgumentSyntax argument } colon } member when
                IsSameSyntaxNode(colon.Name, member) && TryGetArgumentParameterSymbolInfo(argument, out var parameter):
                return parameter;
            case ExpressionSyntax expression:
                return BindExpressionSymbol(expression, cancellationToken);
            case StatementSyntax statement:
                return TryGetBoundNodeForSemanticQuery(statement, out var bound) && bound is BoundStatement result
                    ? result.GetSymbolInfo()
                    : SymbolInfo.None;
            default:
                return BindIncrementalSymbol(node);
        }
    }

    private SymbolInfo BindInvokedName(SimpleNameSyntax name, InvocationExpressionSyntax call)
    {
        if (TryBindInterestRegion(call, out var region))
        {
            if (TryGetInvokedExpressionSymbolInfo(region, name, out var invoked))
                return invoked;

            var regionInfo = region.GetSymbolInfo();
            if (HasSymbolInfo(regionInfo))
                return regionInfo;
        }

        var bound = GetBoundNode(call);
        var info = TryGetInvokedExpressionSymbolInfo(bound, name, out var target) ? target : bound.GetSymbolInfo();
        // An existing region already supplied the invocation context.
        if (region is not null || HasSymbolInfo(info))
            return info;

        if (TryRebindInvocationAfterRefreshingFunctionArguments(call, out var rebound) ||
            TryLookupPipelineInvocationSymbol(call, name.Identifier.ValueText, out rebound) ||
            TryBindExactSymbol(name, out rebound))
            return rebound;

        Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBinderFallback();
        return GetBinder(name).BindSymbol(name);
    }

    private SymbolInfo BindMemberName(IdentifierNameSyntax name, MemberAccessExpressionSyntax access, CancellationToken cancellationToken)
    {
        if (TryResolveMemberAccessFromVisibleReceiver(access, name, out var info) ||
            TryBindExactSymbol(name, out info) ||
            TryBindExactSymbol(access, out info))
            return info;

        if (access.Parent is not InvocationExpressionSyntax call)
            return GetQueryExpression(access)?.GetSymbolInfo() ?? SymbolInfo.None;

        var isTarget = IsSameSyntaxNode(call.Expression, access);
        if (isTarget && TryBindExactSymbol(call, out info))
            return info;

        info = GetSymbolInfo(call, cancellationToken);
        if (HasSymbolInfo(info))
            return info;

        info = GetQueryExpression(access)?.GetSymbolInfo() ?? SymbolInfo.None;
        if (HasSymbolInfo(info))
            return info;

        if (GetOperation(call, cancellationToken) is InvocationOperation { TargetMethod: { } method })
            return new SymbolInfo(method);

        if (isTarget)
        {
            ClearCachedSemanticState(access);
            ClearCachedSemanticState(call);
            if (GetQueryExpression(call) is BoundInvocationExpression refreshed)
                return new SymbolInfo(refreshed.Method);
        }

        return info;
    }

    private SymbolInfo BindReceiverName(IdentifierNameSyntax receiver, MemberAccessExpressionSyntax access)
    {
        if (TryBindExactSymbol(receiver, out var exact))
            return exact;

        var bound = GetQueryExpression(access);
        if (bound is not null)
        {
            var info = bound is BoundMemberAccessExpression member
                ? member.Receiver?.GetSymbolInfo() ?? SymbolInfo.None
                : bound.GetSymbolInfo();
            if (HasSymbolInfo(info))
                return info;

            if (TryFindBoundNodeBySyntax(bound, receiver, out var child))
            {
                var resolved = child switch
                {
                    BoundExpression expression => expression.GetSymbolInfo(),
                    BoundStatement statement => statement.GetSymbolInfo(),
                    _ => default
                };
                if (HasSymbolInfo(resolved))
                    return resolved;
            }
        }

        return BindIncrementalSymbol(receiver);
    }

    private BoundExpression? GetQueryExpression(ExpressionSyntax expression)
        => TryGetBoundNodeForSemanticQuery(expression, out var bound) ? bound as BoundExpression : null;

    private SymbolInfo BindIncrementalSymbol(SyntaxNode node)
    {
        Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBinderFallback();
        return GetBinderForIncrementalSemanticQuery(node).BindSymbol(node);
    }

    private SymbolInfo BindExpressionSymbol(ExpressionSyntax expression, CancellationToken cancellationToken)
    {
        if (IsExpressionWithoutDirectSymbol(expression))
            return SymbolInfo.None;

        if (TryGetCachedBoundNode(expression) is BoundExpression cached && !IsLikelyStaleFunctionBodyNode(cached))
        {
            var cachedInfo = cached.GetSymbolInfo();
            if (HasSymbolInfo(cachedInfo))
                return cachedInfo;
        }

        if (expression is not (InvocationExpressionSyntax or InfixOperatorExpressionSyntax or PrefixOperatorExpressionSyntax) &&
            TryBindExactSymbol(expression, out var exact))
            return exact;

        if (expression is InvocationExpressionSyntax call && TryResolveInvocationOperatorFromReceiver(call, out var op))
            return op;

        if (TryBindInterestRegion(expression, out var region))
        {
            var regionInfo = region.GetSymbolInfo();
            if (HasSymbolInfo(regionInfo))
                return regionInfo;
        }

        var boundInfo = GetQueryExpression(expression)?.GetSymbolInfo() ?? SymbolInfo.None;
        if (HasSymbolInfo(boundInfo))
            return boundInfo;

        if (expression is InvocationExpressionSyntax)
        {
            var full = GetBoundNode(expression).GetSymbolInfo();
            if (HasSymbolInfo(full))
            {
                Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBinderFallback();
                return full;
            }
        }

        if (TryRebindExpressionFromEnclosingFunctionContext(expression, out var contextual))
            return contextual;

        if (TryResolveInterestLocalSymbol(expression, allowBinding: true) is { } local)
            return new SymbolInfo(local);

        var fallback = GetBinderForIncrementalSemanticQuery(expression).BindSymbol(expression);
        if (HasSymbolInfo(fallback))
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBinderFallback();
            return fallback;
        }

        Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoOperationFallback();
        Symbol? symbol = GetOperation(expression, cancellationToken) switch
        {
            FieldReferenceOperation fieldReference => fieldReference.Field,
            PropertyReferenceOperation property => property.Property,
            MethodReferenceOperation method => method.Method,
            MemberReferenceOperation member => member.Symbol,
            InvocationOperation invocation => invocation.TargetMethod,
            ParameterReferenceOperation parameter => parameter.Parameter,
            LocalReferenceOperation reference => reference.Local,
            VariableReferenceOperation variable => variable.Variable,
            _ => null
        };
        return symbol is null ? boundInfo : new SymbolInfo(symbol);
    }
}
