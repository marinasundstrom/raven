using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class ConstructorAlternative
{
    internal static BoundExpression? Bind(InvocationCalleeServices host, NamedTypeSymbol type,
        string name, InvocationExpressionSyntax syntax)
    {
        var inputs = syntax.ArgumentList.Arguments;
        if (!HasExplicitParameters(inputs) || Applicable(host, type, syntax))
            return null;

        NamedTypeSymbol? selected = null;
        foreach (var candidate in host.NamedTypes(name))
        {
            if (!ConstructorInference.IsOpen(candidate))
                continue;

            var constructors = Candidates(host, candidate, inputs.Count);
            if (constructors.IsDefaultOrEmpty)
                continue;

            var arguments = InvocationArgumentBinding.Bind(host, constructors, inputs, out var failed, null, null, []);
            if (failed)
                continue;

            var inferred = ConstructorInference.FromArguments(host, candidate, arguments);
            if (inferred is null || SymbolEqualityComparer.Default.Equals(inferred, candidate))
                continue;

            if (selected is not null)
            {
                var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
                host.Scope.Diagnostics.ReportCallIsAmbiguous(selected.ToDisplayString(format),
                    inferred.ToDisplayString(format), syntax.GetLocation());
                return new BoundErrorExpression(host.ErrorType, null, BoundExpressionReason.Ambiguous);
            }

            selected = inferred;
        }

        return selected is null ? null : host.Construct(selected, syntax);
    }

    private static ImmutableArray<MethodSymbol> Candidates(InvocationCalleeServices host, NamedTypeSymbol type, int count)
        => MethodGroupBinding.Filter(host.Scope.Compilation,
            ConstructorCandidateLookup.ForBinding(host, type.Constructors), count, null);

    private static bool HasExplicitParameters(SeparatedSyntaxList<ArgumentSyntax> inputs)
    {
        foreach (var input in inputs)
        {
            if (input.Expression is FunctionExpressionSyntax function && ParameterCount(function) > 0)
                return true;
        }
        return false;
    }

    private static int ParameterCount(FunctionExpressionSyntax function) => function switch
    {
        ParenthesizedFunctionExpressionSyntax list => list.ParameterList.Parameters.Count,
        SimpleFunctionExpressionSyntax single when !single.Parameter.Identifier.IsMissing => 1,
        _ => 0
    };

    private static bool Applicable(InvocationCalleeServices host, NamedTypeSymbol type, InvocationExpressionSyntax syntax)
    {
        var scope = host.Scope;
        using var probe = scope.Diagnostics.CreateNonReportingScope();
        var inputs = syntax.ArgumentList.Arguments;
        var constructors = Candidates(host, type, inputs.Count);
        if (constructors.IsDefaultOrEmpty)
            return false;

        // Keep the original array unless a signature is rejected.
        ImmutableArray<MethodSymbol>.Builder? filtered = null;
        for (var i = 0; i < constructors.Length; i++)
        {
            var constructor = constructors[i];
            if (Compatible(host, constructor, inputs))
                filtered?.Add(constructor);
            else if (filtered is null)
            {
                filtered = ImmutableArray.CreateBuilder<MethodSymbol>(constructors.Length - 1);
                filtered.AddRange(constructors, i);
            }
        }

        if (filtered is not null)
        {
            if (filtered.Count == 0)
                return false;
            constructors = filtered.DrainToImmutable();
        }

        var arguments = InvocationArgumentBinding.Bind(host, constructors, inputs, out var failed, null, null, []);
        if (failed)
            return false;

        return OverloadResolver.ResolveOverload(constructors, arguments, scope.Compilation,
            binder: scope, canBindLambda: host.Compatible, callSyntax: syntax).Success;
    }

    private static bool Compatible(InvocationCalleeServices host, MethodSymbol constructor, SeparatedSyntaxList<ArgumentSyntax> inputs)
    {
        for (var i = 0; i < inputs.Count; i++)
        {
            var input = inputs[i];
            if (input.Expression is not FunctionExpressionSyntax function)
                continue;

            var position = InvocationTargetHints.Index(constructor, input, i, null, null);
            if (position < 0)
                return false;

            var target = InvocationTargetHints.Target(constructor, position, input, inputs.Count, null, null);
            if (target is NullableTypeSymbol nullable)
                target = nullable.UnderlyingType;
            if (target is not NamedTypeSymbol { TypeKind: TypeKind.Delegate } signature ||
                signature.GetDelegateInvokeMethod() is not { } invoke)
                return false;

            var parameters = invoke.Parameters;
            if (parameters.Length != ParameterCount(function))
                return false;

            for (var j = 0; j < parameters.Length; j++)
            {
                var parameter = function is SimpleFunctionExpressionSyntax single
                    ? single.Parameter
                    : ((ParenthesizedFunctionExpressionSyntax)function).ParameterList.Parameters[j];
                if (parameter.TypeAnnotation?.Type is { } annotation && !host.AcceptsAnnotation(parameters[j].Type, annotation))
                    return false;
            }
        }
        return true;
    }
}
