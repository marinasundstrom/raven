using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// Argument placement is independent of conversion classification and binding.
internal static class OverloadArgumentMapper
{
    internal static bool Accepts(MethodSymbol method, BoundExpression? receiver, BoundArgument[] arguments)
    {
        var parameters = method.Parameters;
        var extension = method.IsExtensionMethod && IsExtensionReceiver(receiver);
        return SupportsArgumentCount(parameters, arguments.Length + (extension ? 1 : 0)) &&
            TryMapArguments(parameters, arguments, extension, out _);
    }

    internal static bool IsExtensionReceiver(BoundExpression? receiver) =>
        receiver is not null and not BoundTypeExpression and not BoundNamespaceExpression;

    internal static bool SupportsArgumentCount(ImmutableArray<ParameterSymbol> parameters, int providedCount)
    {
        if (providedCount < 0)
            return false;
        if (providedCount >= parameters.Length)
            return providedCount == parameters.Length || !parameters.IsEmpty && parameters[^1].IsVarParams;

        // Only omitted slots can prevent a shorter call from matching.
        for (var i = parameters.Length - 1; i >= providedCount; i--)
        {
            var parameter = parameters[i];
            if (!parameter.HasExplicitDefaultValue && !parameter.IsVarParams)
                return false;
        }
        return true;
    }

    internal static bool TryMapArguments(
        ImmutableArray<ParameterSymbol> parameters,
        IReadOnlyList<BoundArgument> arguments,
        bool treatAsExtension,
        out BoundArgument?[] orderedArguments)
    {
        return TryMapArguments(parameters, arguments, treatAsExtension, out orderedArguments, out _, out _);
    }

    internal static bool TryMapArguments(
        ImmutableArray<ParameterSymbol> parameters,
        IReadOnlyList<BoundArgument> arguments,
        bool treatAsExtension,
        out BoundArgument?[] orderedArguments,
        out BoundArgument[] paramsArguments,
        out int paramsParameterIndex)
    {
        orderedArguments = new BoundArgument?[parameters.Length];
        paramsArguments = Array.Empty<BoundArgument>();
        paramsParameterIndex = -1;

        var nextPositional = treatAsExtension ? 1 : 0;
        var maxNamedIndex = -1;
        var collector = paramsArguments;
        var collected = 0;

        var hasParamsParameter = parameters.Length > nextPositional && parameters[^1].IsVarParams;
        if (hasParamsParameter)
            paramsParameterIndex = parameters.Length - 1;

        var count = arguments.Count;
        for (var i = 0; i < count; i++)
        {
            var argument = arguments[i];
            if (argument.Name is { } name)
            {
                var parameterIndex = FindParameterIndex(parameters, name);
                if (parameterIndex < 0)
                    return false;

                if (treatAsExtension && parameterIndex == 0)
                    return false;

                if (parameterIndex == paramsParameterIndex)
                {
                    if (collected != 0)
                        return false;

                    // Named arguments can use normal or expanded collector form.
                    // Conversion classification chooses the collection or element.
                    collector = [argument];
                    collected = 1;
                }
                else
                {
                    if (orderedArguments[parameterIndex] is not null || argument.IsSpread)
                        return false;

                    orderedArguments[parameterIndex] = argument;
                }

                if (parameterIndex > maxNamedIndex)
                    maxNamedIndex = parameterIndex;
                continue;
            }

            while (nextPositional < parameters.Length &&
                   nextPositional != paramsParameterIndex &&
                   orderedArguments[nextPositional] is not null)
                nextPositional++;

            if (nextPositional >= parameters.Length || nextPositional <= maxNamedIndex)
                return false;

            if (nextPositional == paramsParameterIndex)
            {
                // All fixed slots are full. Only positional arguments can follow.
                if (collected == 0)
                    collector = new BoundArgument[count - i];
                collector[collected++] = argument;
                continue;
            }

            if (argument.IsSpread)
                return false;

            orderedArguments[nextPositional] = argument;
            nextPositional++;
        }

        var requiredStart = treatAsExtension ? 1 : 0;
        for (var i = requiredStart; i < parameters.Length; i++)
        {
            if (i == paramsParameterIndex)
                continue;

            if (orderedArguments[i] is null && !parameters[i].HasExplicitDefaultValue)
                return false;
        }

        paramsArguments = collector;
        return true;
    }

    internal static int FindParameterIndex(ImmutableArray<ParameterSymbol> parameters, string name)
    {
        // Raven convention: primary constructor parameters are declared PascalCase (e.g. Message, Code)
        // but named argument labels in call sites are camelCase (e.g. message:, code:).
        // Use OrdinalIgnoreCase so that both conventions resolve to the correct parameter.
        for (int i = 0; i < parameters.Length; i++)
        {
            if (string.Equals(parameters[i].Name, name, StringComparison.OrdinalIgnoreCase))
                return i;
        }

        return -1;
    }
}
