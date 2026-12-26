using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// Argument placement is independent of conversion classification and binding.
internal static class OverloadArgumentMapper
{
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
        var seenNamed = false;
        var paramsBuilder = new List<BoundArgument>();

        var hasParamsParameter = parameters.Length > nextPositional && parameters[^1].IsVarParams;
        if (hasParamsParameter)
            paramsParameterIndex = parameters.Length - 1;

        foreach (var argument in arguments)
        {
            if (argument.Name is { } name)
            {
                var parameterIndex = FindParameterIndex(parameters, name);
                if (parameterIndex < 0)
                    return false;

                if (treatAsExtension && parameterIndex == 0)
                    return false;

                if (parameterIndex == paramsParameterIndex)
                {
                    if (orderedArguments[parameterIndex] is not null || paramsBuilder.Count > 0)
                        return false;

                    // Named arguments can use normal or expanded collector form.
                    // Conversion classification chooses the collection or element.
                    paramsBuilder.Add(argument);
                }
                else
                {
                    if (orderedArguments[parameterIndex] is not null || argument.IsSpread)
                        return false;

                    orderedArguments[parameterIndex] = argument;
                }

                seenNamed = true;
                if (parameterIndex > maxNamedIndex)
                    maxNamedIndex = parameterIndex;
                continue;
            }

            while (nextPositional < parameters.Length &&
                   nextPositional != paramsParameterIndex &&
                   orderedArguments[nextPositional] is not null)
                nextPositional++;

            if (nextPositional >= parameters.Length)
            {
                if (paramsParameterIndex >= 0 && orderedArguments[paramsParameterIndex] is null)
                {
                    paramsBuilder.Add(argument);
                    continue;
                }

                return false;
            }

            if (nextPositional == paramsParameterIndex)
            {
                if (orderedArguments[paramsParameterIndex] is not null)
                    return false;

                if (seenNamed && nextPositional <= maxNamedIndex)
                    return false;

                paramsBuilder.Add(argument);
                continue;
            }

            if (seenNamed && nextPositional <= maxNamedIndex)
                return false;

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

        paramsArguments = paramsBuilder.ToArray();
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
