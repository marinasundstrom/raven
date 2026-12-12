using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis;

internal static class MethodParameterQueries
{
    internal static bool TryGetCount(MethodSymbol method, out int count)
    {
        if (method is IMethodParameterInfo info)
            return info.TryGetParameterCount(out count);

        var parameters = method.Parameters;
        count = parameters.IsDefault ? 0 : parameters.Length;
        return !parameters.IsDefault;
    }

    // A successful null result means the signature is known to have no parameters.
    internal static bool TryGetFirstType(MethodSymbol method, out TypeSymbol? type)
    {
        if (method is IMethodParameterInfo info)
        {
            if (info.TryGetParameterType(0, out type))
                return true;

            type = null;
            return info.TryGetParameterCount(out var count) && count == 0;
        }

        var parameters = method.Parameters;
        type = parameters.IsDefaultOrEmpty ? null : parameters[0].Type;
        return !parameters.IsDefault;
    }

    internal static bool TryGetType(MethodSymbol method, int index, [NotNullWhen(true)] out TypeSymbol? type)
    {
        if (method is IMethodParameterInfo info)
            return info.TryGetParameterType(index, out type);

        var parameters = method.Parameters;
        if (parameters.IsDefault || index < 0 || index >= parameters.Length)
        {
            type = null;
            return false;
        }

        type = parameters[index].Type;
        return type is not null;
    }

    internal static bool TryGetRequiredCount(MethodSymbol method, int parameterOffset, out int requiredCount, out bool hasParams)
    {
        requiredCount = 0;
        hasParams = false;
        if (parameterOffset < 0)
            return false;

        if (method is IMethodParameterInfo info)
        {
            if (!info.TryGetParameterCount(out var parameterCount) || parameterOffset > parameterCount)
                return false;

            for (var i = parameterOffset; i < parameterCount; i++)
            {
                if (!info.TryGetParameterUsage(i, out var isOptional, out var isVariadic))
                    return false;

                hasParams |= isVariadic;
                if (!isOptional && !isVariadic)
                    requiredCount++;
            }
            return true;
        }

        var parameters = method.Parameters;
        if (parameters.IsDefault || parameterOffset > parameters.Length)
            return false;

        for (var i = parameterOffset; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var isVariadic = parameter.IsVarParams;
            hasParams |= isVariadic;
            if (!isVariadic && !parameter.HasExplicitDefaultValue)
                requiredCount++;
        }
        return true;
    }
}
