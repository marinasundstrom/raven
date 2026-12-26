namespace Raven.CodeAnalysis;

// Candidate placement/expansion is shared; expression evaluation remains host-owned.
internal static class OverloadApplicability
{
    internal static bool TryMatch(
        MethodSymbol method,
        BoundArgument[] arguments,
        BoundExpression? receiver,
        bool treatAsExtension,
        OverloadApplicabilityServices services,
        out int score,
        out bool expanded)
    {
        score = 0;
        expanded = false;
        int parameterIndex = 0;
        var parameters = method.Parameters;

        if (treatAsExtension)
        {
            if (receiver is null || receiver.Type is null)
            {
                services.ReportComparison(parameters[parameterIndex], receiver?.Type, OverloadArgumentComparisonResult.NullArgumentType, "receiver is missing or has no type");
                return false;
            }

            services.ThrowIfCancellationRequested();

            if (!services.TryEvaluateArgument(parameters[parameterIndex], receiver, RefKind.None, ref score))
                return false;

            parameterIndex++;
        }

        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, treatAsExtension, out var mappedArguments, out var paramsArguments, out var paramsParameterIndex))
            return false;

        for (; parameterIndex < parameters.Length; parameterIndex++)
        {
            services.ThrowIfCancellationRequested();

            if (parameterIndex == paramsParameterIndex)
            {
                var mappedParamsArgument = mappedArguments[parameterIndex];
                if (mappedParamsArgument is not null)
                {
                    if (!services.TryEvaluateArgument(parameters[parameterIndex], mappedParamsArgument.Value.Expression, mappedParamsArgument.Value.RefKind, ref score))
                        return false;

                    continue;
                }

                if (paramsArguments.Length == 1 &&
                    !paramsArguments[0].IsSpread &&
                    paramsArguments[0].Type is TypeSymbol singleParamsType)
                {
                    var singleParamsConversion = services.ClassifyConversion(singleParamsType, parameters[parameterIndex].Type, includeUserDefined: true);
                    if (singleParamsConversion.IsImplicit)
                    {
                        // Normal-form params binding: a single array-like argument maps directly.
                        if (!services.TryEvaluateArgument(parameters[parameterIndex], paramsArguments[0].Expression, paramsArguments[0].RefKind, ref score))
                            return false;

                        continue;
                    }
                }

                // Only collecting individual elements uses expanded form.
                expanded = true;
                score += 1;
                foreach (var paramsArgument in paramsArguments)
                {
                    services.ThrowIfCancellationRequested();

                    if (paramsArgument.IsSpread)
                    {
                        if (!services.TryEvaluateArgument(parameters[parameterIndex], paramsArgument.Expression, paramsArgument.RefKind, ref score))
                            return false;

                        continue;
                    }

                    if (!services.TryEvaluateParamsElement(parameters[parameterIndex], paramsArgument.Expression, ref score))
                        return false;
                }

                continue;
            }

            var mapped = mappedArguments[parameterIndex];
            if (mapped is null)
            {
                if (!parameters[parameterIndex].HasExplicitDefaultValue)
                {
                    services.ReportComparison(parameters[parameterIndex], argumentType: null, OverloadArgumentComparisonResult.MissingArgument, "no argument supplied");
                    return false;
                }

                services.ReportComparison(parameters[parameterIndex], argumentType: null, OverloadArgumentComparisonResult.DefaultValueUsed, "default parameter value used");

                continue;
            }

            // Captures are expression conversions. An arbitrary string has no such conversion.
            if (mapped.Value.DirectInterpolation is not null && mapped.Value.RefKind == RefKind.None &&
                parameters[parameterIndex].RefKind == RefKind.None && services.IsInterpolationCapture(parameters[parameterIndex].Type))
                continue;

            if (!services.TryEvaluateArgument(parameters[parameterIndex], mapped.Value.Expression, mapped.Value.RefKind, ref score))
                return false;
        }

        return true;
    }

}
