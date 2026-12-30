using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryGetFunctionExpressionDelegateType(
        FunctionExpressionSyntax functionExpression,
        out TypeSymbol? delegateType)
    {
        if (_functionExpressionDelegateTypeCache.TryGetValue(functionExpression, out var cachedDelegateType) &&
            cachedDelegateType.TypeKind != TypeKind.Error &&
            !ContainsTypeParameter(cachedDelegateType))
        {
            delegateType = cachedDelegateType;
            return true;
        }

        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            !IsLikelyStaleFunctionBodyNode(cachedFunction) &&
            cachedFunction.DelegateType is not null)
        {
            delegateType = cachedFunction.DelegateType;
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        if (TryGetContextualBoundFunctionExpression(functionExpression, out var contextualFunction) &&
            contextualFunction.DelegateType is not null &&
            contextualFunction.DelegateType.TypeKind != TypeKind.Error)
        {
            delegateType = contextualFunction.DelegateType;
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        if (TryGetAvailableFunctionExpressionDelegateType(functionExpression, out delegateType))
        {
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        delegateType = null;
        return false;
    }

    private void CacheFunctionExpressionDelegateType(
        FunctionExpressionSyntax functionExpression,
        TypeSymbol? delegateType)
    {
        if (delegateType is not null &&
            delegateType.TypeKind != TypeKind.Error &&
            !ContainsTypeParameter(delegateType) &&
            !ContainsErrorTypeShallow(delegateType))
        {
            _functionExpressionDelegateTypeCache[functionExpression] = delegateType;
        }
    }

    internal bool TryGetAvailableFunctionExpressionDelegateType(
        FunctionExpressionSyntax functionExpression,
        out TypeSymbol? delegateType)
    {
        delegateType = null;

        if (functionExpression.Parent is not ArgumentSyntax argument ||
            argument.Parent is not ArgumentListSyntax argumentList ||
            argumentList.Parent is not InvocationExpressionSyntax invocation)
        {
            return false;
        }

        var name = argument.NameColon?.Name.Identifier.ValueText;
        var argumentIndex = 0;
        if (name is null)
        {
            foreach (var current in argumentList.Arguments)
            {
                if (IsSameSyntaxNode(current, argument))
                    break;
                argumentIndex++;
            }
            if (argumentIndex >= argumentList.Arguments.Count)
                return false;
        }

        if (TryGetCachedFunctionExpressionDelegateTypeFromInvocation(invocation, argumentIndex, name, out delegateType))
            return true;

        if (invocation.Parent is InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken
            } pipeExpression &&
            IsSameSyntaxNode(pipeExpression.Right, invocation) &&
            TryGetAvailableTypeInfo(pipeExpression.Left, out var pipeReceiverTypeInfo) &&
            (pipeReceiverTypeInfo.Type ?? pipeReceiverTypeInfo.ConvertedType) is { TypeKind: not TypeKind.Error } pipeReceiverType &&
            TryGetAvailablePipeInvocationCandidates(invocation, out var pipeMethods) &&
            TryGetDelegateTypeFromCandidateParameter(pipeMethods, name, argumentIndex + 1, pipeReceiverType, out delegateType))
        {
            return true;
        }

        if (invocation.Expression is MemberAccessExpressionSyntax memberAccess)
        {
            var extensionReceiverType = TryGetAvailableReceiverType(memberAccess.Expression);
            if (extensionReceiverType is { TypeKind: not TypeKind.Error })
            {
                var hasExtensionMethods = TryGetAvailableExtensionInvocationCandidates(invocation, out var extensionMethods);
                if (hasExtensionMethods &&
                    TryGetDelegateTypeFromCandidateParameter(extensionMethods, name, argumentIndex + 1, extensionReceiverType, out delegateType))
                {
                    return true;
                }
            }
        }

        return TryGetAvailableInvocationCandidates(invocation, out var methods) &&
               TryGetDelegateTypeFromCandidateParameter(methods, name, argumentIndex, receiverType: null, out delegateType);
    }

    internal bool TryGetAvailableFunctionExpressionReturnType(
        FunctionExpressionSyntax functionExpression,
        out TypeSymbol? returnType)
    {
        if (_functionExpressionSymbolCache.TryGetValue(functionExpression, out var cachedMethod) &&
            cachedMethod.ReturnType.TypeKind != TypeKind.Error &&
            !ContainsTypeParameter(cachedMethod.ReturnType))
        {
            returnType = cachedMethod.ReturnType;
            return true;
        }

        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            !IsLikelyStaleFunctionBodyNode(cachedFunction) &&
            cachedFunction.ReturnType.TypeKind != TypeKind.Error &&
            !ContainsTypeParameter(cachedFunction.ReturnType))
        {
            returnType = cachedFunction.ReturnType;
            return true;
        }

        if (TryGetAvailableFunctionExpressionDelegateType(functionExpression, out var delegateType) &&
            delegateType is NamedTypeSymbol namedDelegateType &&
            namedDelegateType.GetDelegateInvokeMethod()?.ReturnType is { TypeKind: not TypeKind.Error } delegateReturnType &&
            !ContainsTypeParameter(delegateReturnType))
        {
            returnType = delegateReturnType;
            return true;
        }

        returnType = null;
        return false;
    }

    private bool TryGetCachedFunctionExpressionDelegateTypeFromInvocation(
        InvocationExpressionSyntax invocation,
        int argumentIndex,
        string? name,
        out TypeSymbol? delegateType)
    {
        delegateType = null;

        if (TryGetCachedInvocationDelegateTypeFromBoundNode(invocation, argumentIndex, name, out delegateType))
            return true;

        if (TryGetCachedInvocationMethods(invocation, out var methods) &&
            !methods.IsDefaultOrEmpty)
        {
            var parameterIndex = GetFunctionArgumentParameterIndex(invocation, methods, argumentIndex, out var receiverType);
            if (TryGetDelegateTypeFromCandidateParameter(methods, name, parameterIndex, receiverType, out delegateType))
                return true;
        }

        return false;
    }

    private bool TryGetCachedInvocationDelegateTypeFromBoundNode(
        InvocationExpressionSyntax invocation,
        int argumentIndex,
        string? name,
        out TypeSymbol? delegateType)
    {
        delegateType = null;

        BoundInvocationExpression? boundInvocation = null;
        if (TryGetCachedBoundNode(invocation) is BoundInvocationExpression cachedInvocation)
        {
            boundInvocation = cachedInvocation;
        }
        else if (invocation.Parent is InfixOperatorExpressionSyntax
        {
            OperatorToken.Kind: SyntaxKind.PipeToken
        } pipeExpression &&
                 IsSameSyntaxNode(pipeExpression.Right, invocation) &&
                 TryGetCachedBoundNode(pipeExpression) is BoundInvocationExpression cachedPipe)
        {
            boundInvocation = cachedPipe;
        }

        if (boundInvocation is null)
            return false;

        var receiverType = boundInvocation.ExtensionReceiver?.Type;
        var parameterIndex = boundInvocation.Method.IsExtensionMethod && boundInvocation.ExtensionReceiver is not null
            ? argumentIndex + 1
            : argumentIndex;

        return TryGetDelegateTypeFromCandidateParameter(
            boundInvocation.Method, name,
            parameterIndex,
            receiverType,
            out delegateType);
    }

    private bool TryGetCachedInvocationMethods(
        InvocationExpressionSyntax invocation,
        out ImmutableArray<MethodSymbol> methods)
    {
        var hasInvocation = TryGetCachedSymbolInfo(invocation, out var invocationInfo);
        var hasExpression = TryGetCachedSymbolInfo(invocation.Expression, out var expressionInfo);
        if (!hasInvocation && !hasExpression)
        {
            methods = [];
            return false;
        }

        var builder = ImmutableArray.CreateBuilder<MethodSymbol>();
        if (hasInvocation)
            AddCachedInvocationMethods(builder, invocationInfo);
        if (hasExpression)
            AddCachedInvocationMethods(builder, expressionInfo);

        methods = builder.ToImmutable();
        return methods.Length > 0;
    }

    private static void AddCachedInvocationMethods(ImmutableArray<MethodSymbol>.Builder builder, SymbolInfo info)
    {
        if (info.Symbol is MethodSymbol method)
            AddCachedInvocationMethod(builder, method);

        if (!info.CandidateSymbols.IsDefaultOrEmpty)
        {
            foreach (var candidate in info.CandidateSymbols)
            {
                if (candidate is MethodSymbol alternative)
                    AddCachedInvocationMethod(builder, alternative);
            }
        }
    }

    private static void AddCachedInvocationMethod(ImmutableArray<MethodSymbol>.Builder builder, MethodSymbol method)
    {
        foreach (var existing in builder)
        {
            if (SymbolEqualityComparer.Default.Equals(existing, method))
                return;
        }

        builder.Add(method);
    }

    private int GetFunctionArgumentParameterIndex(
        InvocationExpressionSyntax invocation,
        ImmutableArray<MethodSymbol> methods,
        int argumentIndex,
        out TypeSymbol? receiverType)
    {
        receiverType = null;

        if (invocation.Parent is InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken
            } pipeExpression &&
            IsSameSyntaxNode(pipeExpression.Right, invocation))
        {
            receiverType = TryGetCachedReceiverType(pipeExpression.Left) ??
                           TryGetAvailableReceiverType(pipeExpression.Left);
            return argumentIndex + 1;
        }

        if (methods.Any(static method => method.IsExtensionMethod) &&
            invocation.Expression is MemberAccessExpressionSyntax memberAccess)
        {
            receiverType = TryGetCachedReceiverType(memberAccess.Expression) ??
                           TryGetAvailableReceiverType(memberAccess.Expression);
            if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
                return argumentIndex + 1;
        }

        return argumentIndex;
    }

    private static bool TryGetDelegateTypeFromCandidateParameter(
        ImmutableArray<MethodSymbol> methods, string? name, int argumentIndex,
        TypeSymbol? receiverType, out TypeSymbol? delegateType)
    {
        delegateType = null;
        if (methods.IsDefaultOrEmpty)
            return false;

        foreach (var method in methods)
        {
            if (TryGetDelegateTypeFromCandidateParameter(method, name, argumentIndex, receiverType, out delegateType))
                return true;
        }

        return false;
    }

    private static bool TryGetDelegateTypeFromCandidateParameter(
        MethodSymbol method, string? name, int argumentIndex,
        TypeSymbol? receiverType, out TypeSymbol? delegateType)
    {
        delegateType = null;
        if (!TryGetFastParameterCount(method, out var count) || count == 0)
            return false;

        var index = name is null ? argumentIndex : OverloadArgumentMapper.FindParameterIndex(method.Parameters, name);
        if (index < 0 || index >= count || !TryGetFastParameterType(method, index, out var parameterType) ||
            parameterType.ContainsErrorType())
            return false;

        if (receiverType is not null &&
            TryGetFastParameterType(method, 0, out var receiverParameterType) &&
            TryInferExtensionReceiverSubstitutions(receiverParameterType, receiverType, out var substitutions))
        {
            parameterType = SubstituteTypeParameters(parameterType, substitutions);
        }

        if (!TryUnwrapCallableDelegateType(parameterType, out var candidateDelegate))
            return false;

        delegateType = candidateDelegate;
        return true;
    }

    private bool TryGetAvailableOrCachedFunctionExpressionDelegateType(
        FunctionExpressionSyntax functionExpression,
        out TypeSymbol? delegateType,
        bool allowCandidateLookup = true)
    {
        if (_functionExpressionDelegateTypeCache.TryGetValue(functionExpression, out var cachedDelegateType) &&
            cachedDelegateType.TypeKind != TypeKind.Error &&
            !ContainsTypeParameter(cachedDelegateType) &&
            !ContainsErrorTypeShallow(cachedDelegateType))
        {
            delegateType = cachedDelegateType;
            return true;
        }

        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            !IsLikelyStaleFunctionBodyNode(cachedFunction) &&
            cachedFunction.DelegateType is not null &&
            cachedFunction.DelegateType.TypeKind != TypeKind.Error)
        {
            delegateType = cachedFunction.DelegateType;
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        if (TryGetTargetTypedFunctionExpressionDelegateType(functionExpression, out delegateType))
        {
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        if (TryGetAvailableFunctionExpressionDelegateType(functionExpression, out delegateType) &&
            delegateType is not null &&
            delegateType.TypeKind != TypeKind.Error)
        {
            CacheFunctionExpressionDelegateType(functionExpression, delegateType);
            return true;
        }

        if (!allowCandidateLookup)
        {
            delegateType = null;
            return false;
        }

        return false;
    }

    private bool TryGetTargetTypedFunctionExpressionDelegateType(
        FunctionExpressionSyntax functionExpression,
        out TypeSymbol? delegateType)
    {
        delegateType = null;

        if (functionExpression.Parent is not EqualsValueClauseSyntax initializer ||
            !IsSameSyntaxNode(initializer.Value, functionExpression) ||
            initializer.Parent is not VariableDeclaratorSyntax
            {
                TypeAnnotation.Type: { } targetTypeSyntax
            })
        {
            return false;
        }

        TypeSymbol? targetType = null;
        if (TryGetAvailableFunctionParameterType(targetTypeSyntax, out var availableTargetType))
            targetType = availableTargetType;
        else if (TryGetAvailableTypeInfo(targetTypeSyntax, out var targetTypeInfo))
            targetType = targetTypeInfo.Type ?? targetTypeInfo.ConvertedType;

        if ((targetType is null || targetType.TypeKind == TypeKind.Error || ContainsTypeParameter(targetType)) &&
            TryBindAvailableTypeSyntax(targetTypeSyntax, out var boundTargetType))
        {
            targetType = boundTargetType;
        }

        if (targetType is null || targetType.TypeKind == TypeKind.Error)
            return false;

        if (!TryUnwrapCallableDelegateType(targetType, out var callableDelegate))
            return false;

        delegateType = callableDelegate;
        return true;
    }
}
