using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryChooseAvailableInvocationMethodCandidate(
        ImmutableArray<MethodSymbol> methods,
        InvocationExpressionSyntax invocation,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out MethodSymbol? method)
    {
        method = TryChooseAvailablePipeInvocationMethodCandidate(methods, invocation) ??
                 TryChooseAvailableInvocationMethodCandidate(methods, invocation);
        return method is not null;
    }

    private static bool TryGetFastRequiredParameterCount(
        MethodSymbol method,
        int parameterOffset,
        out int requiredCount,
        out bool hasParams)
        => MethodParameterQueries.TryGetRequiredCount(method, parameterOffset, out requiredCount, out hasParams);

    private MethodSymbol? TryChooseAvailableInvocationMethodCandidate(
        IEnumerable<MethodSymbol> methods,
        InvocationExpressionSyntax invocation)
    {
        var argumentTypes = GetAvailableArgumentTypes(invocation);
        if (argumentTypes is null)
            return null;

        MethodSymbol? selected = null;
        var selectedScore = int.MinValue;
        var ambiguous = false;
        foreach (var method in methods)
        {
            if (!TryScoreAvailableInvocationCandidate(method, invocation, argumentTypes, out var score))
                continue;

            if (score > selectedScore)
            {
                selected = method;
                selectedScore = score;
                ambiguous = false;
            }
            else if (score == selectedScore)
            {
                ambiguous = true;
            }
        }

        return ambiguous ? null : selected;
    }

    private TypeSymbol?[]? GetAvailableArgumentTypes(InvocationExpressionSyntax invocation)
    {
        var arguments = invocation.ArgumentList.Arguments;
        if (arguments.Count == 0)
            return [];
        foreach (var argument in arguments)
        {
            if (argument.NameColon is not null)
                return null;
        }

        var types = new TypeSymbol?[arguments.Count];
        for (var i = 0; i < arguments.Count; i++)
        {
            var expression = arguments[i].Expression;
            if (expression is FunctionExpressionSyntax)
                continue;

            var type = TryGetNonContextualAvailableArgumentType(expression);
            if (type is null || type.TypeKind == TypeKind.Error)
                return null;

            types[i] = type;
        }

        return types;
    }

    private bool TryScoreAvailableInvocationCandidate(
        MethodSymbol method,
        InvocationExpressionSyntax invocation,
        TypeSymbol?[] argumentTypes,
        out int score)
    {
        score = 0;

        var receiverOffset = IsAvailableExtensionReceiverInvocation(method, invocation) ? 1 : 0;
        if (receiverOffset == 1 &&
            !TryScoreAvailableExtensionReceiver(method, invocation, ref score))
        {
            return false;
        }

        if (!TryGetFastParameterCount(method, out var parameterCount) ||
            parameterCount < receiverOffset ||
            !TryGetFastRequiredParameterCount(method, receiverOffset, out var required, out var hasParams) ||
            argumentTypes.Length < required || argumentTypes.Length > parameterCount - receiverOffset || hasParams)
            return false;

        var arguments = invocation.ArgumentList.Arguments;
        for (var i = 0; i < argumentTypes.Length; i++)
        {
            var index = i + receiverOffset;
            if (arguments[i].Expression is FunctionExpressionSyntax function)
            {
                if (!TryGetFastParameterType(method, index, out var callable) ||
                    !TryScoreAvailableFunctionExpressionArgument(function, callable, ref score))
                    return false;
                continue;
            }

            if (method is IMethodParameterInfo)
            {
                if (ParameterConversionQueries.TryScore(argumentTypes[i], method, index, ref score, out var handled))
                    continue;
                if (handled)
                    return false;
            }

            if (!TryGetFastParameterType(method, index, out var parameterType) ||
                !TryScoreAvailableArgumentConversion(argumentTypes[i], parameterType, ref score))
                return false;
        }

        return true;
    }

    private bool TryScoreAvailableExtensionReceiver(
        MethodSymbol method,
        InvocationExpressionSyntax invocation,
        ref int score)
    {
        if (invocation.Expression is not MemberAccessExpressionSyntax memberAccess)
            return false;

        var receiverType = TryGetAvailableReceiverType(memberAccess.Expression) ??
                           TryGetCachedReceiverType(memberAccess.Expression);
        if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
            return false;

        var handled = false;
        if (ParameterConversionQueries.TryScore(receiverType, method, 0, ref score, out handled))
        {
            return true;
        }

        if (handled)
            return false;

        return TryGetFastParameterType(method, 0, out var parameterType) &&
               parameterType is not null &&
               TryScoreAvailableArgumentConversion(receiverType, parameterType, ref score);
    }

    private static bool TryScoreAvailableFunctionExpressionArgument(
        FunctionExpressionSyntax functionExpression,
        TypeSymbol parameterType,
        ref int score)
    {
        if (!TryUnwrapCallableDelegateType(parameterType, out var delegateType) ||
            delegateType.GetDelegateInvokeMethod() is not { } invokeMethod)
        {
            if (IsSystemDelegateType(parameterType))
            {
                score += 1;
                return true;
            }

            return false;
        }

        var explicitParameterCount = functionExpression switch
        {
            SimpleFunctionExpressionSyntax simple when !simple.Parameter.Identifier.IsMissing => 1,
            ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.ParameterList.Parameters.Count,
            _ => 0
        };

        if (invokeMethod.Parameters.Length != explicitParameterCount)
            return false;

        score += IsExpressionTreeDelegateParameter(parameterType) ? 7 : 6;
        return true;
    }

    private static bool IsSystemDelegateType(TypeSymbol type)
    {
        var plainType = type.GetNonNullableType();
        return string.Equals(plainType.ContainingNamespace?.ToDisplayString(), "System", StringComparison.Ordinal) &&
               (string.Equals(plainType.Name, "Delegate", StringComparison.Ordinal) ||
                string.Equals(plainType.Name, "MulticastDelegate", StringComparison.Ordinal));
    }

    private bool TryScoreAvailableArgumentConversion(TypeSymbol? argumentType, TypeSymbol parameterType, ref int score)
    {
        if (argumentType is null ||
            argumentType.TypeKind == TypeKind.Error ||
            parameterType.TypeKind == TypeKind.Error)
        {
            return false;
        }

        if (SymbolEqualityComparer.Default.Equals(argumentType, parameterType) ||
            SymbolEqualityComparer.Default.Equals(argumentType.GetNonNullableType(), parameterType.GetNonNullableType()))
        {
            score += 8;
            return true;
        }

        var conversion = Compilation.ClassifyConversion(argumentType, parameterType, includeUserDefined: false);
        if (!conversion.Exists || !conversion.IsImplicit)
            return false;

        score += conversion.IsIdentity ? 8 : 4;
        return true;
    }

    private bool IsAvailableExtensionReceiverInvocation(MethodSymbol method, InvocationExpressionSyntax invocation)
    {
        if (!method.IsExtensionMethod ||
            invocation.Expression is not MemberAccessExpressionSyntax memberAccess)
        {
            return false;
        }

        return !TryResolveAvailableTypeExpression(memberAccess.Expression, out _);
    }

    private static bool TryGetFastParameterCount(MethodSymbol method, out int count)
        => MethodParameterQueries.TryGetCount(method, out count);

    private static bool TryGetFastParameterType(
        MethodSymbol method,
        int index,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? type)
        => MethodParameterQueries.TryGetType(method, index, out type);
}
