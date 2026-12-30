using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private TypeSymbol? TryGetNonContextualAvailableArgumentType(ExpressionSyntax expression)
    {
        if (TryGetCachedBoundNode(expression) is BoundExpression cachedExpression &&
            !IsLikelyStaleFunctionBodyNode(cachedExpression))
        {
            var type = cachedExpression.Type ?? cachedExpression.GetConvertedType();
            if (type is not null && type.TypeKind != TypeKind.Error)
                return type;
        }

        if (TryGetNodeInterestSymbolType(expression, out var symbolType) &&
            symbolType is not null &&
            symbolType.TypeKind != TypeKind.Error)
        {
            return symbolType;
        }

        if (expression is IdentifierNameSyntax &&
            TryGetAvailableTypeInfo(expression, out var availableIdentifierTypeInfo) &&
            (availableIdentifierTypeInfo.Type ?? availableIdentifierTypeInfo.ConvertedType) is { TypeKind: not TypeKind.Error } availableSymbolType)
        {
            return availableSymbolType;
        }

        if (TryGetAvailableLiteralType(expression, out var literalType) &&
            literalType is not null &&
            literalType.TypeKind != TypeKind.Error)
        {
            return literalType;
        }

        if (expression is WithExpressionSyntax withExpression &&
            TryGetWithReceiverType(withExpression.Expression, out var withReceiverType) &&
            withReceiverType is not null &&
            withReceiverType.TypeKind != TypeKind.Error)
        {
            return withReceiverType;
        }

        if (expression is InvocationExpressionSyntax invocation &&
            TryGetAvailableInvocationCandidates(invocation, allowSourceDeclarationBinding: false, out var invocationCandidates) &&
            TryGetCommonAvailableInvocationReturnType(invocationCandidates, out var invocationReturnType) &&
            invocationReturnType is not null &&
            invocationReturnType.TypeKind != TypeKind.Error)
        {
            return invocationReturnType;
        }

        if (expression is InvocationExpressionSyntax symbolInvocation &&
            TryGetAvailableInvocationSymbolInfo(symbolInvocation, out var invocationInfo) &&
            invocationInfo.Symbol is MethodSymbol selectedMethod &&
            GetInvocationReturnType(selectedMethod) is { TypeKind: not TypeKind.Error } selectedReturnType)
        {
            return selectedReturnType;
        }

        return null;
    }

    private TypeSymbol? TryGetCachedReceiverType(ExpressionSyntax receiver)
    {
        if (TryGetCachedTypeInfo(receiver, out var receiverTypeInfo) &&
            HasTypeInfo(receiverTypeInfo))
        {
            var receiverType = receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType;
            if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
                return receiverType;
        }

        if (TryGetCachedBoundNode(receiver) is BoundExpression cachedExpression)
        {
            var receiverType = cachedExpression.Type ?? cachedExpression.GetConvertedType();
            if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
                return receiverType;
        }

        if (TryGetCachedSymbolInfo(receiver, out var receiverInfo))
            return GetTypeFromSymbol(receiverInfo.Symbol?.UnderlyingSymbol ?? receiverInfo.Symbol);

        return null;
    }

    private TypeSymbol? TryGetAvailableReceiverType(ExpressionSyntax receiver)
    {
        if (receiver is InvocationExpressionSyntax receiverInvocation &&
            TryGetAvailableInvocationReceiverReturnType(receiverInvocation, out var invocationReceiverType))
        {
            return invocationReceiverType;
        }

        if (TryGetAvailableTypeInfo(receiver, out var receiverTypeInfo))
        {
            var receiverType = receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType;
            if (receiverType is not null && receiverType.TypeKind != TypeKind.Error)
                return receiverType;
        }

        if (receiver is ParenthesizedExpressionSyntax parenthesized)
            return TryGetAvailableReceiverType(parenthesized.Expression);

        if (TryGetAvailableSymbolInfo(receiver, out var receiverInfo))
        {
            return GetTypeFromSymbol(receiverInfo.Symbol?.UnderlyingSymbol ?? receiverInfo.Symbol);
        }

        return null;
    }

    private bool TryGetAvailableInvocationReceiverReturnType(
        InvocationExpressionSyntax invocation,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? returnType)
    {
        returnType = null;

        if (!TryGetAvailableInvocationCandidates(invocation, out var candidates) ||
            candidates.IsDefaultOrEmpty)
        {
            return false;
        }

        var resolvedCandidates = candidates.RemoveAll(HasUnresolvedMethodTypeParameters);
        var candidateMethods = resolvedCandidates.IsDefaultOrEmpty
            ? candidates
            : resolvedCandidates;

        MethodSymbol? selectedMethod = null;
        if (TryChooseAvailableInvocationMethodCandidate(candidateMethods, invocation, out var chosenMethod))
        {
            selectedMethod = chosenMethod;
        }
        else if (TryGetAvailableInvocationSymbolInfo(invocation, out var symbolInfo) &&
                 symbolInfo.Symbol is MethodSymbol symbolMethod)
        {
            selectedMethod = symbolMethod;
        }

        if (selectedMethod is not null)
        {
            if (GetInvocationReturnType(selectedMethod) is { } selectedReturnType &&
                IsUsefulAvailableExpressionType(selectedReturnType))
            {
                returnType = selectedReturnType;
                StoreTypeMapping(
                    invocation,
                    AvailableIdentity(selectedReturnType));
                StoreSymbolMapping(invocation, new SymbolInfo(selectedMethod, ImmutableArray<Symbol>.CastUp(candidates)));
                return true;
            }
        }

        if (TryGetBestAvailableInvocationReturnType(invocation, candidates, out returnType) &&
            returnType is not null &&
            returnType.TypeKind != TypeKind.Error)
        {
            StoreTypeMapping(invocation, AvailableIdentity(returnType));
            return true;
        }

        return false;
    }

    private static bool HasUnresolvedMethodTypeParameters(MethodSymbol method)
    {
        if (method.TypeParameters.IsDefaultOrEmpty)
            return false;

        if (ContainsTypeParameter(method.ReturnType))
            return true;

        foreach (var parameter in method.Parameters)
        {
            if (ContainsTypeParameter(parameter.Type))
                return true;
        }

        return false;
    }

    private static bool IsExpressionTreeDelegateParameter(TypeSymbol type)
        => ExpressionTreeTypes.IsExpressionTreeType(type);

    private static bool TryUnwrapCallableDelegateType(TypeSymbol type, [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamedTypeSymbol? delegateType)
        => ExpressionTreeTypes.TryUnwrapCallableDelegate(type, out delegateType);
}
