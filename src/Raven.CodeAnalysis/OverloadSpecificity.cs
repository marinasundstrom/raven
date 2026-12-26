using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class OverloadSpecificity
{
    internal static bool IsMoreSpecific(
        MethodSymbol candidate,
        MethodSymbol current,
        BoundArgument[] arguments,
        BoundExpression? receiver,
        OverloadSpecificityServices compilation)
    {
        bool better = false;
        var candParams = candidate.Parameters;
        var currentParams = current.Parameters;

        if (arguments.Any(static a => a.Expression is BoundFunctionExpression { Symbol: LambdaSymbol { IsAsync: true } }))
        {
            var candidateTaskDepth = OverloadSignatureComparison.GetTaskDepth(candidate.ReturnType);
            var currentTaskDepth = OverloadSignatureComparison.GetTaskDepth(current.ReturnType);

            if (candidateTaskDepth < currentTaskDepth)
                return true;

            if (currentTaskDepth < candidateTaskDepth)
                return false;
        }

        bool candidateIsExtension = compilation.HasExtensionReceiver(candidate) && receiver is not null;
        bool currentIsExtension = compilation.HasExtensionReceiver(current) && receiver is not null;
        if (candidateIsExtension != currentIsExtension)
            return !currentIsExtension;

        // Nullable reference annotations do not distinguish otherwise identical
        // constructed signatures. Compare the original generic parameter shapes
        // so M<T>(Func<Task<T>>) wins over M<T>(Func<T>) for Func<Task<int>>.
        if (candidate.IsGenericMethod && current.IsGenericMethod &&
            OverloadSignatureComparison.HaveEquivalentParameterTypes(candParams, currentParams, SymbolEqualityComparer.IgnoringNullability))
        {
            var specificity = OverloadSignatureComparison.CompareGenericParameterSpecificity(candidate, current);
            if (specificity != 0)
                return specificity > 0;
        }

        if (candidateIsExtension && currentIsExtension && receiver?.Type is TypeSymbol receiverType)
        {
            var candParamType = candParams[0].Type;
            var currentParamType = currentParams[0].Type;

            var candImplicit = IsImplicitConversion(compilation, receiverType, candParamType);
            var currentImplicit = IsImplicitConversion(compilation, receiverType, currentParamType);

            if (candImplicit && !currentImplicit)
            {
                better = true;
            }
            else if (!candImplicit && currentImplicit)
            {
                return false;
            }

            // The implicit receiver behaves like a first argument. If one receiver parameter type
            // implicitly converts to the other (but not vice versa), prefer the more specific one.
            // This is the rule that should distinguish IQueryable<T> from IEnumerable<T> for
            // extension methods such as Queryable.Select vs Enumerable.Select.
            var candToCurrent = IsImplicitConversion(compilation, candParamType, currentParamType);
            var currentToCand = IsImplicitConversion(compilation, currentParamType, candParamType);

            if (candToCurrent && !currentToCand)
            {
                better = true;
            }
            else if (!candToCurrent && currentToCand)
            {
                return false;
            }

            var candDist = OverloadConversionRanking.GetInheritanceDistance(GetUnderlying(receiverType), GetUnderlying(candParamType));
            var currDist = OverloadConversionRanking.GetInheritanceDistance(GetUnderlying(receiverType), GetUnderlying(currentParamType));

            if (candDist < currDist)
                better = true;
            else if (currDist < candDist)
                return false;
        }

        if (!OverloadArgumentMapper.TryMapArguments(candParams, arguments, candidateIsExtension, out var candidateMapped,
                out var candidateParamsArguments, out var candidateParamsIndex))
            return false;
        if (!OverloadArgumentMapper.TryMapArguments(currentParams, arguments, currentIsExtension, out var currentMapped,
                out var currentParamsArguments, out var currentParamsIndex))
            return false;

        RestoreNormalParamsArgument(candParams, candidateMapped, candidateParamsArguments, candidateParamsIndex);
        RestoreNormalParamsArgument(currentParams, currentMapped, currentParamsArguments, currentParamsIndex);

        void RestoreNormalParamsArgument(ImmutableArray<ParameterSymbol> parameters,
            BoundArgument?[] mapped, BoundArgument[] collected, int paramsIndex)
        {
            // Mapping separates collector arguments before normal/expanded form
            // is known. Include a normal-form array in conversion comparisons.
            if (paramsIndex >= 0 && collected.Length == 1 && !collected[0].IsSpread &&
                collected[0].Type is { } argumentType &&
                IsImplicitConversion(compilation, argumentType, parameters[paramsIndex].Type))
            {
                mapped[paramsIndex] = collected[0];
            }
        }

        var candidateMap = BuildArgumentParameterMap(candidateMapped, arguments, candidateIsExtension);
        var currentMap = BuildArgumentParameterMap(currentMapped, arguments, currentIsExtension);

        for (int i = 0; i < arguments.Length; i++)
        {
            compilation.ThrowIfCancellationRequested();

            var candidateParameterIndex = candidateMap[i];
            var currentParameterIndex = currentMap[i];

            if (candidateParameterIndex < 0 || currentParameterIndex < 0)
                continue;

            if (arguments[i].Expression is BoundAddressOfExpression { IsTypeInferredOutArgument: true })
                continue;

            var argType = arguments[i].Expression.Type;
            if (argType is null)
                continue;

            var candParamType = candParams[candidateParameterIndex].Type;
            var currentParamType = currentParams[currentParameterIndex].Type;

            if (arguments[i].DirectInterpolation is not null)
            {
                if (currentParamType.SpecialType == SpecialType.System_String && compilation.IsInterpolationCapture(candParamType))
                {
                    better = true;
                    continue;
                }
                if (candParamType.SpecialType == SpecialType.System_String && compilation.IsInterpolationCapture(currentParamType))
                    return false;
            }

            // Prefer a concrete delegate type (e.g. RequestDelegate) over the catch-all
            // `System.Delegate` / `System.MulticastDelegate` overload when both are applicable.
            // IMPORTANT: Decide immediately so later heuristics (like inheritance distance)
            // do not accidentally prefer `System.Delegate`.
            if (candParamType is NamedTypeSymbol candNamed && currentParamType is NamedTypeSymbol currentNamed)
            {
                var candIsSystemDelegate = IsSystemDelegateLike(candNamed);
                var currentIsSystemDelegate = IsSystemDelegateLike(currentNamed);

                if (candIsSystemDelegate != currentIsSystemDelegate)
                {
                    // Candidate wins iff it is NOT the System.Delegate-like parameter.
                    return !candIsSystemDelegate;
                }
            }

            if (argType.TypeKind == TypeKind.Null)
            {
                var candImplicit = IsImplicitConversion(compilation, candParamType, currentParamType);
                var currentImplicit = IsImplicitConversion(compilation, currentParamType, candParamType);

                if (candImplicit && !currentImplicit)
                {
                    better = true;
                }
                else if (!candImplicit && currentImplicit)
                {
                    return false;
                }

                continue;
            }

            // C# §12.6.4.4: when a lambda argument converts to both D and Expression<D>,
            // neither conversion is better. Skip this argument so the extension-receiver
            // distance (which correctly prefers IQueryable<T> over IEnumerable<T>) can decide.
            if (arguments[i].Expression is BoundFunctionExpression &&
                candParamType is NamedTypeSymbol candParamNamed &&
                currentParamType is NamedTypeSymbol currentParamNamed)
            {
                var candIsExprTree = ExpressionTreeTypes.TryGetDelegateType(candParamNamed, out _);
                var currIsExprTree = ExpressionTreeTypes.TryGetDelegateType(currentParamNamed, out _);

                if (candIsExprTree != currIsExprTree)
                    continue;
            }

            // A lambda can target several delegates with identical input types.
            // Compare their result conversions rather than the provisional delegate
            // assigned while binding an earlier overload candidate.
            if (arguments[i].Expression is BoundFunctionExpression { Symbol: not LambdaSymbol { IsAsync: true } } &&
                GetLambdaTargetInvoke(candParamType) is { } candidateInvoke &&
                GetLambdaTargetInvoke(currentParamType) is { } currentInvoke &&
                OverloadSignatureComparison.HaveEquivalentParameterTypes(candidateInvoke.Parameters, currentInvoke.Parameters, SymbolEqualityComparer.IgnoringNullability))
            {
                var candidateReturnsUnit = candidateInvoke.ReturnType.SpecialType is SpecialType.System_Void or SpecialType.System_Unit;
                var currentReturnsUnit = currentInvoke.ReturnType.SpecialType is SpecialType.System_Void or SpecialType.System_Unit;
                if (candidateReturnsUnit != currentReturnsUnit)
                {
                    if (candidateReturnsUnit)
                        return false;
                    better = true;
                    continue;
                }

                if (candidateReturnsUnit && currentReturnsUnit)
                {
                    // Func<TResult> with TResult inferred as unit has the same source
                    // return type as Action, but the two callback contracts differ.
                    var candidateDefinition = candidateInvoke.OriginalDefinition ?? candidateInvoke;
                    var currentDefinition = currentInvoke.OriginalDefinition ?? currentInvoke;
                    var candidateStoresResult = candidateDefinition.ReturnType is TypeParameterSymbol;
                    var currentStoresResult = currentDefinition.ReturnType is TypeParameterSymbol;
                    if (candidateStoresResult != currentStoresResult)
                    {
                        if (candidateStoresResult != compilation.UsesInhabitedDelegateResults)
                            return false;
                        better = true;
                        continue;
                    }
                }

                var candidateReturnToCurrent = IsImplicitConversion(compilation, candidateInvoke.ReturnType, currentInvoke.ReturnType);
                var currentReturnToCandidate = IsImplicitConversion(compilation, currentInvoke.ReturnType, candidateInvoke.ReturnType);
                if (candidateReturnToCurrent && !currentReturnToCandidate)
                    better = true;
                else if (!candidateReturnToCurrent && currentReturnToCandidate)
                    return false;
                continue;
            }

            var candidateIsSpanConversion = IsImplicitSpanConversion(compilation, argType, candParamType);
            var currentIsSpanConversion = IsImplicitSpanConversion(compilation, argType, currentParamType);
            if (candidateIsSpanConversion != currentIsSpanConversion)
            {
                if (candidateIsSpanConversion)
                {
                    better = true;
                    continue;
                }

                return false;
            }

            if (TypeInferenceMatcher.TryGetSpanTypeInfo(candParamType, out var candidateSpanElement, out var candidateIsReadOnly) &&
                TypeInferenceMatcher.TryGetSpanTypeInfo(currentParamType, out var currentSpanElement, out var currentIsReadOnly))
            {
                if (candidateIsReadOnly != currentIsReadOnly &&
                    SymbolEqualityComparer.Default.Equals(candidateSpanElement, currentSpanElement))
                {
                    if (candidateIsReadOnly)
                    {
                        better = true;
                        continue;
                    }

                    return false;
                }
            }

            // Tie-breaker (C#-like): if one parameter type implicitly converts to the other (but not vice versa),
            // prefer the more specific type. This is essential for numeric overload resolution where inheritance
            // distance is not informative (e.g. byte -> int vs byte -> double/decimal).
            {
                // Prefer candidates that can use a standard implicit conversion from the actual argument.
                // This avoids ambiguous picks where one candidate only works through user-defined conversions.
                var candStandardFromArg = compilation.ClassifyStandardExpressionConversion(arguments[i].Expression, candParamType);
                var currentStandardFromArg = compilation.ClassifyStandardExpressionConversion(arguments[i].Expression, currentParamType);

                if (candStandardFromArg.Exists && candStandardFromArg.IsImplicit &&
                    (!currentStandardFromArg.Exists || !currentStandardFromArg.IsImplicit))
                {
                    better = true;
                    continue;
                }

                if ((!candStandardFromArg.Exists || !candStandardFromArg.IsImplicit) &&
                    currentStandardFromArg.Exists && currentStandardFromArg.IsImplicit)
                {
                    return false;
                }

                var candToCurrent = IsImplicitConversion(compilation, candParamType, currentParamType);
                var currentToCand = IsImplicitConversion(compilation, currentParamType, candParamType);

                if (candToCurrent && !currentToCand)
                {
                    better = true;
                    // A better conversion target is decisive for this argument.
                    // Inheritance distance cannot represent array covariance and
                    // must not reverse this result for an implemented interface.
                    continue;
                }
                else if (!candToCurrent && currentToCand)
                {
                    return false;
                }
            }

            var candType = GetUnderlying(candParamType);
            var currentType = GetUnderlying(currentParamType);
            var underlyingArgType = GetUnderlying(argType);

            var candDist = OverloadConversionRanking.GetInheritanceDistance(underlyingArgType, candType);
            var currDist = OverloadConversionRanking.GetInheritanceDistance(underlyingArgType, currentType);

            if (candDist < currDist)
                better = true;
            else if (currDist < candDist)
                return false;
        }

        // When inference makes a generic candidate's parameter sequence
        // equivalent to a non-generic candidate, the non-generic member is the
        // more specific declaration. Conversion scores cannot distinguish this
        // case because both constructed signatures accept the same argument
        // types.
        if (!better &&
            candidate.IsGenericMethod != current.IsGenericMethod &&
            OverloadSignatureComparison.HaveEquivalentParameterTypes(candidate.Parameters, current.Parameters))
        {
            return !candidate.IsGenericMethod;
        }

        // A same-signature declaration in a derived class hides the inherited
        // declaration, including when their result types differ.
        if (!better && !candidateIsExtension && !currentIsExtension &&
            candidate.Arity == current.Arity &&
            OverloadSignatureComparison.HaveEquivalentParameterTypes(candParams, currentParams, SymbolEqualityComparer.IgnoringNullability) &&
            candidate.ContainingType is { TypeKind: TypeKind.Class } candidateOwner &&
            current.ContainingType is { TypeKind: TypeKind.Class } currentOwner &&
            !SymbolEqualityComparer.Default.Equals(candidateOwner, currentOwner))
        {
            if (OverloadConversionRanking.GetInheritanceDistance(candidateOwner, currentOwner) != int.MaxValue)
                return true;
            if (OverloadConversionRanking.GetInheritanceDistance(currentOwner, candidateOwner) != int.MaxValue)
                return false;
        }

        // When supplied arguments have equivalent parameter types, prefer the
        // overload that needs no default arguments. Two overloads that both
        // require defaults remain ambiguous; fewer omitted arguments is not a
        // general ranking rule. Better conversions above still take precedence.
        if (!better && !(candParams.Length > 0 && candParams[^1].IsVarParams) &&
            !(currentParams.Length > 0 && currentParams[^1].IsVarParams))
        {
            var equivalentSuppliedTypes = !candidateIsExtension ||
                SymbolEqualityComparer.IgnoringNullability.Equals(candParams[0].Type, currentParams[0].Type);
            for (var i = 0; equivalentSuppliedTypes && i < arguments.Length; i++)
            {
                equivalentSuppliedTypes = candidateMap[i] >= 0 && currentMap[i] >= 0 &&
                    SymbolEqualityComparer.IgnoringNullability.Equals(
                        candParams[candidateMap[i]].Type, currentParams[currentMap[i]].Type);
            }

            if (equivalentSuppliedTypes)
            {
                var candidateUsesDefaults = candidateMapped.Skip(candidateIsExtension ? 1 : 0).Any(argument => argument is null);
                var currentUsesDefaults = currentMapped.Skip(currentIsExtension ? 1 : 0).Any(argument => argument is null);
                if (candidateUsesDefaults != currentUsesDefaults)
                    return !candidateUsesDefaults;
            }
        }

        return better;
    }

    private static MethodSymbol? GetLambdaTargetInvoke(TypeSymbol typeInput)
    {
        var type = typeInput.GetNonNullableType();
        if (ExpressionTreeTypes.TryGetDelegateType(type, out var expressionDelegate))
            return expressionDelegate.GetDelegateInvokeMethod();
        return (type as NamedTypeSymbol)?.GetDelegateInvokeMethod();
    }

    private static bool IsImplicitConversion(TypeInferenceServices compilation, TypeSymbol source, TypeSymbol destination)
    {
        var conversion = compilation.ClassifyConversion(source, destination, includeUserDefined: true);
        return conversion.Exists && conversion.IsImplicit;
    }

    internal static bool IsImplicitSpanConversion(
        TypeInferenceServices compilation,
        TypeSymbol sourceInput,
        TypeSymbol destination)
    {
        var source = GetUnderlying(sourceInput);

        if (!TypeInferenceMatcher.TryGetSpanTypeInfo(destination, out _, out var destinationIsReadOnly))
            return false;

        var isSupportedSource =
            source is ArrayTypeSymbol { Rank: 1 } ||
            TypeInferenceMatcher.TryGetSpanTypeInfo(source, out _, out _) ||
            destinationIsReadOnly && source.SpecialType == SpecialType.System_String;

        return isSupportedSource && IsImplicitConversion(compilation, source, destination);
    }

    private static int[] BuildArgumentParameterMap(
        BoundArgument?[] orderedArguments,
        BoundArgument[] originalArguments,
        bool treatAsExtension)
    {
        var map = new int[originalArguments.Length];
        Array.Fill(map, -1);

        for (int parameterIndex = treatAsExtension ? 1 : 0; parameterIndex < orderedArguments.Length; parameterIndex++)
        {
            var argument = orderedArguments[parameterIndex];
            if (argument is null)
                continue;

            for (int argumentIndex = 0; argumentIndex < originalArguments.Length; argumentIndex++)
            {
                if (map[argumentIndex] < 0 && originalArguments[argumentIndex] == argument.Value)
                {
                    map[argumentIndex] = parameterIndex;
                    break;
                }
            }
        }

        return map;
    }

    internal static bool IsSystemDelegateLike(NamedTypeSymbol type)
    {
        var definition = type.OriginalDefinition ?? type;
        return definition.ContainingType is null && definition.ContainingNamespace is
        { Name: "System", ContainingNamespace.IsGlobalNamespace: true } &&
            definition.MetadataName is "Delegate" or "MulticastDelegate";
    }

    private static TypeSymbol GetUnderlying(TypeSymbol type) => type switch
    {
        NullableTypeSymbol nt => nt.UnderlyingType,
        LiteralTypeSymbol lt => lt.UnderlyingType,
        _ => type,
    };
}
