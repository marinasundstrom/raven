using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal bool TryGetAvailablePipeInvocationCandidates(InvocationExpressionSyntax invocation, out ImmutableArray<MethodSymbol> methods)
    {
        methods = ImmutableArray<MethodSymbol>.Empty;

        if (invocation.Parent is not InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken
            } pipeExpression ||
            !IsSameSyntaxNode(pipeExpression.Right, invocation))
        {
            return false;
        }

        var methodName = invocation.Expression switch
        {
            IdentifierNameSyntax identifier => identifier.Identifier.ValueText,
            MemberAccessExpressionSyntax { Name: IdentifierNameSyntax identifier } => identifier.Identifier.ValueText,
            _ => null
        };
        if (string.IsNullOrWhiteSpace(methodName))
            return false;

        if (!TryGetAvailableTypeInfo(pipeExpression.Left, out var receiverTypeInfo))
            return false;

        var receiverType = receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType;
        if (receiverType is null || receiverType.TypeKind == TypeKind.Error)
            return false;

        using var sourceNamespaceLookupSuppression = Compilation.SuppressSourceNamespaceLookupDeclarationCompletion();
        var extensions = LookupApplicableExtensionMembers(
            receiverType,
            invocation,
            methodName,
            kinds: ExtensionMemberKinds.InstanceMethods | ExtensionMemberKinds.StaticMethods);
        var supplied = invocation.ArgumentList.Arguments.Count + 1;
        var candidates = new List<(MethodSymbol Method, int Score)>();
        foreach (var method in extensions.InstanceMethods.Concat(extensions.StaticMethods))
        {
            if (!string.Equals(method.Name, methodName, StringComparison.Ordinal) ||
                !AcceptsPipeArgumentCount(method, supplied))
                continue;

            var candidate = ConstructAvailableExtensionCandidate(method, receiverType, invocation);
            var score = ScoreAvailablePipeCandidate(candidate, invocation, receiverType);
            if (score >= 0)
                candidates.Add((candidate, score));
        }

        if (candidates.Count == 0)
            return false;

        methods = candidates.Count == 1
            ? [candidates[0].Method]
            : candidates.OrderByDescending(static candidate => candidate.Score)
                .Select(static candidate => candidate.Method)
                .ToImmutableArray();
        return true;
    }

    private static bool AcceptsPipeArgumentCount(MethodSymbol method, int supplied)
    {
        if (!TryGetFastParameterCount(method, out var count) || count < supplied)
            return false;

        // Only the unsupplied suffix can use defaults. Leave expanded params to binding.
        return count == supplied ||
            TryGetFastRequiredParameterCount(method, supplied, out var required, out var hasParams) &&
            required == 0 && !hasParams;
    }

    private MethodSymbol? TryChooseAvailablePipeInvocationMethodCandidate(
        IEnumerable<MethodSymbol> methods,
        InvocationExpressionSyntax invocation)
    {
        if (invocation.Parent is not InfixOperatorExpressionSyntax
            {
                OperatorToken.Kind: SyntaxKind.PipeToken
            } pipeExpression ||
            !IsSameSyntaxNode(pipeExpression.Right, invocation) ||
            !TryGetAvailableTypeInfo(pipeExpression.Left, out var receiverTypeInfo) ||
            (receiverTypeInfo.Type ?? receiverTypeInfo.ConvertedType) is not { TypeKind: not TypeKind.Error } receiverType)
        {
            return null;
        }

        MethodSymbol? selected = null;
        var selectedScore = int.MinValue;
        var isAmbiguous = false;

        foreach (var method in methods)
        {
            var score = ScoreAvailablePipeCandidate(method, invocation, receiverType);
            if (score < 0)
                continue;

            if (score > selectedScore)
            {
                selected = method;
                selectedScore = score;
                isAmbiguous = false;
            }
            else if (score == selectedScore)
            {
                isAmbiguous = true;
            }
        }

        return isAmbiguous ? null : selected;
    }

    private int ScoreAvailablePipeCandidate(MethodSymbol method, InvocationExpressionSyntax invocation, TypeSymbol receiverType)
    {
        var compatibility = GetPipeInvocationArgumentCompatibility(method, invocation);
        if (compatibility < 0)
            return -1;

        var score = compatibility * 100;
        var parameters = method.Parameters;
        if (parameters.Length == 0)
            return score;

        var target = parameters[0].Type;
        if (target is { TypeKind: not TypeKind.Error })
        {
            if (SymbolEqualityComparer.Default.Equals(target, receiverType))
                score += 20;
            else if (Compilation.ClassifyConversion(receiverType, target, includeUserDefined: false).Exists)
                score += 10;
        }

        if (parameters.Length > 1 && IsExpressionTreeDelegateParameter(parameters[1].Type))
            score += 2;

        // Prefer an otherwise equivalent overload that needs no defaults.
        if (parameters.Length == invocation.ArgumentList.Arguments.Count + 1)
            score++;

        return score;
    }

    private int GetPipeInvocationArgumentCompatibility(MethodSymbol method, InvocationExpressionSyntax invocation)
    {
        var score = 0;
        var arguments = invocation.ArgumentList.Arguments;
        var parameters = method.Parameters;
        for (var argumentIndex = 0; argumentIndex < arguments.Count; argumentIndex++)
        {
            var parameterIndex = argumentIndex + 1;
            if (parameterIndex >= parameters.Length)
                return -1;

            var parameterType = parameters[parameterIndex].Type;
            if (parameterType is null || parameterType.TypeKind == TypeKind.Error)
                continue;

            var argumentExpression = arguments[argumentIndex].Expression;
            if (argumentExpression is FunctionExpressionSyntax functionExpression &&
                TryUnwrapCallableDelegateType(parameterType, out var delegateType) &&
                delegateType.GetDelegateInvokeMethod() is { } invokeMethod)
            {
                var explicitParameterCount = functionExpression switch
                {
                    SimpleFunctionExpressionSyntax simple when !simple.Parameter.Identifier.IsMissing => 1,
                    ParenthesizedFunctionExpressionSyntax parenthesized => parenthesized.ParameterList.Parameters.Count,
                    _ => 0
                };

                if (invokeMethod.Parameters.Length != explicitParameterCount)
                    return -1;

                score += IsExpressionTreeDelegateParameter(parameterType) ? 2 : 1;
            }
            else if (TryGetNonContextualAvailableArgumentType(argumentExpression) is { TypeKind: not TypeKind.Error } argumentType)
            {
                if (SymbolEqualityComparer.Default.Equals(argumentType, parameterType))
                {
                    score += 4;
                    continue;
                }

                if (Compilation.ClassifyConversion(argumentType, parameterType, includeUserDefined: false).Exists)
                {
                    score += 3;
                    continue;
                }

                return -1;
            }
        }

        return score;
    }
}
