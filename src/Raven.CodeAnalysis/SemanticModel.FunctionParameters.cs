using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    public ParameterSymbol? GetFunctionExpressionParameterSymbol(ParameterSyntax parameterSyntax)
    {
        ValidateSyntaxNode(parameterSyntax, nameof(parameterSyntax));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        EnsureContainingFreestandingMacroReplacementSyntax(parameterSyntax);
        if (TryGetMacroReplacementSyntax(parameterSyntax, out var macroReplacement) &&
            macroReplacement is ParameterSyntax replacementParameter &&
            !ReferenceEquals(replacementParameter, parameterSyntax))
        {
            return GetFunctionExpressionParameterSymbolCore(
                replacementParameter,
                allowDeclaredSymbolFallback: true);
        }

        return GetFunctionExpressionParameterSymbolCore(parameterSyntax, allowDeclaredSymbolFallback: true);
    }

    internal ParameterSymbol? GetFunctionExpressionParameterSymbolForDeclaredLookup(ParameterSyntax parameterSyntax)
        => GetFunctionExpressionParameterSymbolCore(parameterSyntax, allowDeclaredSymbolFallback: false);

    private ParameterSymbol? GetFunctionExpressionParameterSymbolCore(
        ParameterSyntax parameterSyntax,
        bool allowDeclaredSymbolFallback)
    {
        var metrics = Compilation.PerformanceInstrumentation.FunctionExpressionParameters;
        var instrumentationStart = metrics.BeginQuery();
        try
        {
            if (TryResolveFunctionExpressionParameterSymbolFast(parameterSyntax, out var fastParameter))
                return fastParameter;

            var functionExpression = GetFunctionParameterOwner(parameterSyntax);
            if (functionExpression is not null)
            {
                var parameter = GetFunctionExpressionParameterSymbol(functionExpression, parameterSyntax);
                if (IsUsableFunctionExpressionParameterSymbol(parameter))
                    return parameter;
            }

            if (!allowDeclaredSymbolFallback)
            {
                metrics.RecordMiss();
                return null;
            }

            if (RequiresCompleteSourceDeclarationSymbol(parameterSyntax))
                Compilation.EnsureSourceDeclarationsComplete();

            var declaredParameter = GetDeclaredSymbol(parameterSyntax) as ParameterSymbol;
            if (IsUsableFunctionExpressionParameterSymbol(declaredParameter))
                return declaredParameter;

            EnsureBindingReadyForSemanticQuery();

            if (functionExpression is not null)
            {
                var readyParameter = GetFunctionExpressionParameterSymbol(functionExpression, parameterSyntax);
                if (IsUsableFunctionExpressionParameterSymbol(readyParameter))
                    return readyParameter;
            }

            var fallbackDeclaredParameter = GetDeclaredSymbol(parameterSyntax) as ParameterSymbol;
            if (fallbackDeclaredParameter is null)
                metrics.RecordMiss();

            return fallbackDeclaredParameter;
        }
        finally
        {
            metrics.EndQuery(instrumentationStart);
        }
    }

    private static bool IsUsableFunctionExpressionParameterSymbol(ParameterSymbol? parameter)
        => parameter?.Type is { } type && !ContainsErrorTypeShallow(type);

    private ParameterSymbol? GetFunctionExpressionParameterSymbol(
        FunctionExpressionSyntax functionExpression,
        ParameterSyntax parameterSyntax)
    {
        if (!_functionExpressionParameterLookupInProgress.TryAdd(functionExpression, 0))
        {
            return null;
        }

        try
        {
            var metrics = Compilation.PerformanceInstrumentation.FunctionExpressionParameters;
            if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedLambda &&
                TryGetFunctionParameterBySyntax(functionExpression, parameterSyntax, cachedLambda.Parameters, out var cachedParameter) &&
                IsUsableFunctionExpressionParameterSymbol(cachedParameter))
            {
                metrics.RecordDirectBoundHit();
                return cachedParameter;
            }

            // A cold query can precede binding of the event accessor call. Resolve
            // the subscription target before trying to bind the lambda in isolation.
            var target = functionExpression.Parent switch
            {
                AssignmentStatementSyntax statement when IsSameSyntaxNode(statement.Right, functionExpression) &&
                    statement.OperatorToken.Kind is SyntaxKind.PlusEqualsToken or SyntaxKind.MinusEqualsToken => statement.Left,
                AssignmentExpressionSyntax expression when IsSameSyntaxNode(expression.Right, functionExpression) &&
                    expression.OperatorToken.Kind is SyntaxKind.PlusEqualsToken or SyntaxKind.MinusEqualsToken => expression.Left,
                _ => null
            };
            if (target is ExpressionSyntax left && GetSymbolInfo(left).Symbol is EventSymbol subscription &&
                TryUnwrapCallableDelegateType(subscription.Type, out var handler))
            {
                CacheFunctionExpressionDelegateType(functionExpression, handler);
                if (TryResolveFunctionExpressionParameterSymbolFast(parameterSyntax, out var inferred))
                    return inferred;
            }

            if (TryGetContextualBoundFunctionExpression(functionExpression, out var contextualLambda) &&
                TryGetFunctionParameterBySyntax(functionExpression, parameterSyntax, contextualLambda.Parameters, out var contextualParameter))
            {
                metrics.RecordContextualHit();
                return contextualParameter;
            }

            metrics.RecordMiss();
            return null;
        }
        finally
        {
            _functionExpressionParameterLookupInProgress.TryRemove(functionExpression, out _);
        }
    }

    private static FunctionExpressionSyntax? GetFunctionParameterOwner(ParameterSyntax parameter)
        => parameter.Parent switch
        {
            SimpleFunctionExpressionSyntax simple => simple,
            ParameterListSyntax { Parent: ParenthesizedFunctionExpressionSyntax function } => function,
            _ => null
        };

    private static bool TryGetFunctionParameterBySyntax(
        FunctionExpressionSyntax functionExpression,
        ParameterSyntax parameterSyntax,
        IEnumerable<ParameterSymbol> parameters,
        [NotNullWhen(true)] out ParameterSymbol? parameterSymbol)
    {
        if (TryGetFunctionParameterIndex(functionExpression, parameterSyntax, out var index) &&
            parameters.ElementAtOrDefault(index) is { } indexed)
        {
            parameterSymbol = indexed;
            return true;
        }

        foreach (var parameter in parameters)
        {
            foreach (var reference in parameter.DeclaringSyntaxReferences)
            {
                if (reference.SyntaxTree == parameterSyntax.SyntaxTree && reference.Span == parameterSyntax.Span)
                {
                    parameterSymbol = parameter;
                    return true;
                }
            }
        }

        parameterSymbol = null;
        return false;
    }

    private static bool TryGetFunctionParameterIndex(
        FunctionExpressionSyntax functionExpression,
        ParameterSyntax parameterSyntax,
        out int parameterIndex)
    {
        switch (functionExpression)
        {
            case ParenthesizedFunctionExpressionSyntax parenthesized:
                var parameters = parenthesized.ParameterList.Parameters;
                for (var i = 0; i < parameters.Count; i++)
                {
                    if (IsSameSyntaxNode(parameters[i], parameterSyntax))
                    {
                        parameterIndex = i;
                        return true;
                    }
                }

                break;

            case SimpleFunctionExpressionSyntax simple:
                if (IsSameSyntaxNode(simple.Parameter, parameterSyntax))
                {
                    parameterIndex = 0;
                    return true;
                }

                break;
        }

        parameterIndex = -1;
        return false;
    }
}
