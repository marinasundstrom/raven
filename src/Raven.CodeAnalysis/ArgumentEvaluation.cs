using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ArgumentEvaluation
{
    internal static bool TryEvaluateParamsElement(
        ParameterSymbol paramsParameter,
        BoundExpression argument,
        ArgumentEvaluationServices services,
        ref int score)
    {
        services.ThrowIfCancellationRequested();

        if (!ParameterCollectionTypes.TryGetElementType(paramsParameter.Type, out var elementType))
            return TryEvaluateArgument(paramsParameter, argument, RefKind.None, services, null, ref score);

        var argumentType = argument.Type;
        if (argumentType is null || services.IsUninhabitedVoid(argumentType))
        {
            services.ReportComparison(paramsParameter, argumentType, OverloadArgumentComparisonResult.NullArgumentType, "params element argument has no valid type");
            return false;
        }

        var conversion = services.ClassifyExpressionConversion(argument, elementType);
        if (!conversion.IsImplicit)
        {
            services.ReportComparison(paramsParameter, argumentType, OverloadArgumentComparisonResult.ConversionFailed, "params element conversion failed");
            return false;
        }

        score += OverloadSpecificity.IsImplicitSpanConversion(services, argumentType, elementType)
            ? 2
            : OverloadConversionRanking.GetConversionScore(conversion);
        services.ReportComparison(paramsParameter, argumentType, OverloadArgumentComparisonResult.Success, "params element conversion succeeded");
        return true;
    }

    internal static bool TryEvaluateArgument(
        ParameterSymbol parameter,
        BoundExpression argument,
        RefKind argumentRefKind,
        ArgumentEvaluationServices services,
        Func<ParameterSymbol, BoundFunctionExpression, bool>? canBindLambda,
        ref int score)
    {
        services.ThrowIfCancellationRequested();

        var argType = argument.Type;
        var parameterTargetType = parameter.Type is NullableTypeSymbol nullableParameterType
            ? nullableParameterType.UnderlyingType
            : parameter.Type;

        if (parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In)
        {
            // Writable storage can be borrowed by a read-only parameter. The
            // reverse direction remains invalid because it would allow mutation.
            if (argumentRefKind != parameter.RefKind &&
                !(parameter.RefKind == RefKind.In && argumentRefKind == RefKind.Ref))
            {
                services.ReportComparison(parameter, argument.Type, OverloadArgumentComparisonResult.RefKindMismatch, "argument ref kind does not match parameter ref kind");
                return false;
            }

            if (parameter.RefKind == RefKind.Out && argument is BoundAddressOfExpression { IsTypeInferredOutArgument: true })
            {
                services.ReportComparison(parameter, parameter.GetByRefElementType(), OverloadArgumentComparisonResult.Success, "untyped output accepts the out parameter type");
                return true;
            }

            if (argType is null)
            {
                services.ReportComparison(parameter, argument.Type, OverloadArgumentComparisonResult.NullArgumentType, "argument type is null");
                return false;
            }

            if (services.IsUninhabitedVoid(argType))
            {
                services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.VoidArgument, "argument type is void");
                return false;
            }

            if (argument is not BoundAddressOfExpression ||
                argType is not AddressTypeSymbol addressType)
            {
                services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.RefKindMismatch, "argument is not an address to match ref/out/in");
                return false;
            }

            var referencedType = addressType.ReferencedType;

            var expectedByRefElementType = parameter.GetByRefElementType();
            // Reference-type nullable annotations are not part of the CLR by-ref
            // signature. They affect input/output contracts and flow, but must not
            // make an otherwise identical ref/out/in storage location inapplicable.
            // The comparer still distinguishes nullable value types because those
            // have a different runtime representation.
            if (!SymbolEqualityComparer.IgnoringNullability.Equals(referencedType, expectedByRefElementType))
            {
                services.ReportComparison(parameter, referencedType, OverloadArgumentComparisonResult.RefKindMismatch, "address type does not match parameter type");
                return false;
            }

            services.ReportComparison(parameter, referencedType, OverloadArgumentComparisonResult.Success, "address argument matches ref/out/in parameter");

            return true;
        }

        if (argumentRefKind != RefKind.None)
        {
            services.ReportComparison(parameter, argument.Type, OverloadArgumentComparisonResult.RefKindMismatch, "ref/out/in argument supplied for non-byref parameter");
            return false;
        }

        // Method group conversions must be validated against the target delegate type.
        // Without this, a method group can appear applicable for unrelated delegate types
        // (e.g. RequestDelegate) which breaks overload resolution for APIs that have both
        // RequestDelegate and System.Delegate overloads (like ASP.NET Minimal APIs).
        if (argument is BoundMethodGroupExpression methodGroup)
        {
            if (parameterTargetType is NamedTypeSymbol target)
            {
                if (target.TypeKind == TypeKind.Delegate)
                {
                    if (!MethodGroupCompatibility.IsCompatible(methodGroup, target, services))
                    {
                        services.ReportComparison(parameter, target, OverloadArgumentComparisonResult.ConversionFailed, "method group is incompatible with delegate");
                        return false;
                    }

                    // Compatible method group => treat as a successful match without further conversion scoring.
                    services.ReportComparison(parameter, target, OverloadArgumentComparisonResult.Success, "method group compatible with delegate");
                    return true;
                }

                // Allow method groups to match System.Delegate / System.MulticastDelegate parameters.
                if (OverloadSpecificity.IsSystemDelegateLike(target))
                {
                    services.ReportComparison(parameter, target, OverloadArgumentComparisonResult.Success, "method group accepted for System.Delegate-like parameter");
                    return true;
                }
            }

            // The bound method-group placeholder is an error type, not a value
            // convertible to every reference type. Use its natural function type
            // for ordinary conversions (for example to object).
            argType = methodGroup.DelegateType;
            if (argType is null || argType.ContainsErrorType())
            {
                services.ReportComparison(parameter, parameterTargetType, OverloadArgumentComparisonResult.ConversionFailed, "method group has no natural function type for this target");
                return false;
            }
        }

        bool lambdaCompatible = false;
        if (argument is BoundFunctionExpression lambda && parameterTargetType is NamedTypeSymbol delegateType)
        {
            // Unwrap Expression<TDelegate> — treat it like a delegate parameter for lambda compatibility,
            // using the inner delegate type for signature checking.
            var isExpressionTree = false;
            var effectiveDelegateType = delegateType;
            if (delegateType.TypeKind != TypeKind.Delegate &&
                ExpressionTreeTypes.TryGetDelegateType(delegateType, out var innerDelegateType))
            {
                effectiveDelegateType = innerDelegateType;
                isExpressionTree = true;
            }

            if (effectiveDelegateType.TypeKind == TypeKind.Delegate)
            {
                if (lambda.Symbol is LambdaSymbol { IsAsync: true })
                {
                    var invoke = effectiveDelegateType.GetDelegateInvokeMethod();
                    string? asyncDetail = null;
                    var asyncCompatible = invoke is not null && AsyncDelegateCompatibility.IsCompatible(lambda, invoke.ReturnType, services.AsyncCallbacks, out asyncDetail);

                    if (!asyncCompatible)
                    {
                        services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.LambdaIncompatible, asyncDetail ?? "async delegate mismatch");
                        return false;
                    }
                }

                var effectiveDelegateTypeArguments = TypeSubstitution.GetShallowTypeArguments(effectiveDelegateType);
                if (effectiveDelegateType.IsGenericType &&
                    !effectiveDelegateTypeArguments.IsDefaultOrEmpty &&
                    effectiveDelegateTypeArguments.Any(static t => t is TypeParameterSymbol))
                {
                    lambdaCompatible = true;
                    services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.Success, isExpressionTree ? "lambda retained for generic expression-tree binding" : "lambda retained for generic delegate binding");
                }
                else if (canBindLambda is not null)
                {
                    if (!canBindLambda(parameter, lambda))
                    {
                        services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.LambdaIncompatible, "lambda rejected by binder callback");
                        return false;
                    }

                    lambdaCompatible = true;
                    services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.Success, "lambda accepted via binder callback");
                }
                else if (!lambda.IsCompatibleWithDelegate(effectiveDelegateType, services.FunctionExpressions))
                {
                    services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.LambdaIncompatible, "lambda signature is incompatible with delegate");
                    return false;
                }
                else
                {
                    lambdaCompatible = true;
                    services.ReportComparison(parameter, effectiveDelegateType, OverloadArgumentComparisonResult.Success, isExpressionTree ? "lambda compatible with expression-tree delegate" : "lambda compatible with delegate");
                }

                argType = lambda.DelegateType ?? argType;
            }
            else if (OverloadSpecificity.IsSystemDelegateLike(delegateType))
            {
                var inferredDelegate = lambda.DelegateType as NamedTypeSymbol;
                if (inferredDelegate is null || inferredDelegate.TypeKind != TypeKind.Delegate)
                {
                    services.ReportComparison(parameter, delegateType, OverloadArgumentComparisonResult.LambdaIncompatible, "lambda does not have an inferred delegate type");
                    return false;
                }

                lambdaCompatible = true;
                argType = inferredDelegate;
                services.ReportComparison(parameter, delegateType, OverloadArgumentComparisonResult.Success, "lambda accepted for System.Delegate-like parameter");
            }
        }

        if (argType is null)
        {
            services.ReportComparison(parameter, argument.Type, OverloadArgumentComparisonResult.NullArgumentType, "argument type is null");
            return false;
        }

        if (services.IsUninhabitedVoid(argType))
        {
            services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.VoidArgument, "argument type is void");
            return false;
        }

        if (argument is BoundAddressOfExpression)
        {
            var conversion = services.ClassifyConversion(argType, parameter.Type, includeUserDefined: true);
            if (!conversion.IsImplicit)
            {
                services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.ConversionFailed, OverloadConversionRanking.DescribeConversion(conversion));
                return false;
            }

            score += OverloadConversionRanking.GetConversionScore(conversion);
            services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.Success, OverloadConversionRanking.DescribeConversion(conversion));
            return true;
        }

        if (!lambdaCompatible)
        {
            // Method groups use the natural function type established above, not
            // their error-type placeholder. Value expressions retain constants.
            var conversion = argument is BoundMethodGroupExpression
                ? services.ClassifyConversion(argType, parameter.Type, includeUserDefined: true)
                : services.ClassifyExpressionConversion(argument, parameter.Type);
            if (!conversion.IsImplicit)
            {
                services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.ConversionFailed, OverloadConversionRanking.DescribeConversion(conversion));
                return false;
            }

            var conversionScore = OverloadSpecificity.IsImplicitSpanConversion(services, argType, parameter.Type)
                ? 2
                : OverloadConversionRanking.GetConversionScore(conversion);

            if (argType.TypeKind == TypeKind.Delegate && parameter.Type.TypeKind == TypeKind.Delegate &&
                SymbolEqualityComparer.IgnoringNullability.Equals(argType, parameter.Type))
            {
                conversionScore = 0;
            }

            if (parameter.Type is NullableTypeSymbol { UnderlyingType.IsValueType: true } nullableParam && !Conversion.IsNullable(argType))
            {
                var liftedConversion = services.ClassifyConversion(argType, nullableParam.UnderlyingType, includeUserDefined: true);
                if (liftedConversion.Exists)
                    conversionScore = OverloadConversionRanking.GetConversionScore(liftedConversion);

                conversionScore++;
            }

            score += conversionScore;
            services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.Success, OverloadConversionRanking.DescribeConversion(conversion));
        }
        else
        {
            services.ReportComparison(parameter, argType, OverloadArgumentComparisonResult.Success, "lambda compatibility accepted");
        }
        return true;
    }

}
