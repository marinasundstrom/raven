using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MethodTypeInference
{
    internal static MethodSymbol? Apply(
        MethodSymbol methodInput,
        BoundExpression? receiver,
        BoundArgument[] arguments,
        MethodTypeInferenceServices compilation,
        ImmutableArray<TypeSymbol> explicitTypeArgumentsInput,
        out TypeArgumentConstraintFailure? constraintFailure,
        bool retainConstraintFailureCandidate = false)
    {
        var method = methodInput;
        var explicitTypeArguments = explicitTypeArgumentsInput;
        constraintFailure = null;
        var treatAsReceiverExtension = compilation.HasExtensionReceiver(method) && receiver is not null;

        if (treatAsReceiverExtension &&
            method.OriginalDefinition is MethodSymbol originalDefinition &&
            !ReferenceEquals(originalDefinition, method))
        {
            method = originalDefinition;
        }

        if (receiver?.Type is not null &&
            !treatAsReceiverExtension &&
            MethodReceiverConstruction.TryConstruct(method, receiver.Type, compilation, out var receiverAdjustedMethod))
        {
            method = receiverAdjustedMethod;
        }

        // Extension lookup may return a method already adjusted for the receiver
        // (e.g. from a constructed extension container type), but the method can
        // still have method-level type parameters (like <E>) that must be inferred.
        if (explicitTypeArguments.IsDefault)
            explicitTypeArguments = ImmutableArray<TypeSymbol>.Empty;

        // Explicit type arguments cannot select a nongeneric overload, including
        // when another candidate admits a partial explicit type-argument list.
        if (!method.IsGenericMethod || method.TypeParameters.IsDefaultOrEmpty || method.TypeParameters.Length == 0)
            return explicitTypeArguments.IsDefaultOrEmpty || method.IsConstructor ? method : null;

        // Already-constructed generic methods (common for extension members on generic extension containers)
        // should not go through method-level inference again.
        // A constructed method may use an enclosing method/type parameter as an
        // argument. That parameter is fixed in this context, not a new inference slot.
        if (method is ConstructedMethodSymbol ||
            (!method.TypeArguments.IsDefaultOrEmpty &&
             method.TypeArguments.Length == method.TypeParameters.Length &&
             method.TypeArguments.All(static t => t is not TypeParameterSymbol)))
        {
            return method;
        }

        var treatAsExtension = treatAsReceiverExtension;

        // If explicit type args were provided, allow partial lists (Raven feature):
        // - if count == arity: construct directly
        // - if count < arity: right-align them to the last type parameters, infer the rest
        // - if count > arity: impossible
        if (!explicitTypeArguments.IsDefaultOrEmpty)
        {
            var constructed = TryConstructMethodWithExplicitAndInference(
                method,
                explicitTypeArguments,
                receiver,
                arguments,
                treatAsExtension,
                compilation,
                out constraintFailure,
                retainConstraintFailureCandidate);

            return constructed;
        }

        // Otherwise infer all method type parameters.
        return TryConstructMethodWithInference(
            method,
            receiver,
            arguments,
            treatAsExtension,
            compilation,
            out constraintFailure,
            retainConstraintFailureCandidate);
    }

    private static MethodSymbol? TryConstructMethodWithExplicitAndInference(
    MethodSymbol method,
    ImmutableArray<TypeSymbol> explicitTypeArguments,
    BoundExpression? receiver,
    BoundArgument[] arguments,
    bool treatAsExtension,
    MethodTypeInferenceServices compilation,
    out TypeArgumentConstraintFailure? constraintFailure,
    bool retainConstraintFailureCandidate)
    {
        constraintFailure = null;

        if (explicitTypeArguments.IsDefaultOrEmpty)
            return TryConstructMethodWithInference(
                method,
                receiver,
                arguments,
                treatAsExtension,
                compilation,
                out constraintFailure,
                retainConstraintFailureCandidate) ?? method;

        var arity = method.TypeParameters.Length;
        if (explicitTypeArguments.Length > arity)
            return null;

        // When the call provides every method type argument explicitly, C# treats the method
        // as fully constructed before checking argument applicability. Do not keep inferring
        // from later arguments (especially lambdas), because metadata delegate signatures like
        // Action<T> can surface void/unit normalization differences that are not type-inference failures.
        if (explicitTypeArguments.Length == arity)
        {
            var finalExplicitArgs = new TypeSymbol[arity];
            for (int i = 0; i < arity; i++)
            {
                compilation.ThrowIfCancellationRequested();

                var normalized = OverloadInferenceTypes.NormalizeType(explicitTypeArguments[i]);
                if (normalized.TypeKind == TypeKind.Error)
                    return null;

                finalExplicitArgs[i] = normalized;
            }

            var immutableExplicitArgs = ImmutableArray.CreateRange(finalExplicitArgs);
            if (!compilation.SatisfiesMethodConstraints(method, immutableExplicitArgs, out constraintFailure))
                return retainConstraintFailureCandidate ? method.Construct(finalExplicitArgs) : null;

            return method.Construct(finalExplicitArgs);
        }

        // Right-align explicit args to the last type parameters.
        var fixedArgs = new TypeSymbol?[arity];
        var offset = AssociatedTypeBinding.ExplicitArgumentOffset(method, explicitTypeArguments.Length);
        for (int i = 0; i < explicitTypeArguments.Length; i++)
        {
            fixedArgs[offset + i] = OverloadInferenceTypes.NormalizeType(explicitTypeArguments[i]);
        }

        var substitutions = new TypeInferenceBounds();

        // Infer every position independently. Explicit arguments win when the final
        // constructed signature is produced, and ordinary applicability then checks
        // arguments against those fixed types. Keeping fixed arguments out of the
        // inference map lets the remaining type parameters collect and widen their
        // bounds without accidentally rewriting an explicit argument.

        var parameters = method.Parameters;
        var parameterIndex = 0;

        if (treatAsExtension)
        {
            if (receiver?.Type is null)
                return null;

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, parameters[parameterIndex].Type, receiver.Type, substitutions, method, allowIdentityInference: true))
                return null;

            parameterIndex++;
        }

        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, treatAsExtension, out var mappedArguments, out var paramsArguments, out var paramsParameterIndex))
            return null;

        for (var argumentParameterIndex = parameterIndex; argumentParameterIndex < parameters.Length; argumentParameterIndex++)
        {
            compilation.ThrowIfCancellationRequested();

            if (argumentParameterIndex == paramsParameterIndex && mappedArguments[argumentParameterIndex] is null)
            {
                if (!ParamsArgumentInference.TryInfer(compilation, parameters[argumentParameterIndex], paramsArguments, substitutions, method))
                    return null;

                continue;
            }

            var mapped = mappedArguments[argumentParameterIndex];
            if (mapped is null)
                continue;

            var expression = mapped.Value.Expression;
            if (expression is BoundAddressOfExpression { IsTypeInferredOutArgument: true })
                continue;

            if (expression is BoundFunctionExpression lambda)
            {
                if (!compilation.TryInferFromLambda(parameters[argumentParameterIndex].Type, lambda, substitutions, method))
                    return null;
                continue;
            }

            if (expression is BoundMethodGroupExpression methodGroup)
            {
                if (!compilation.TryInferFromMethodGroup(
                        parameters[argumentParameterIndex].Type,
                        methodGroup,
                        substitutions,
                        method,
                        out constraintFailure))
                    return null;
                continue;
            }

            var argumentType = expression.Type;
            if (argumentType is null || argumentType.TypeKind == TypeKind.Error)
                continue;

            var parameterType = parameters[argumentParameterIndex].Type;
            if (parameters[argumentParameterIndex].RefKind is RefKind.Ref or RefKind.Out or RefKind.In)
            {
                parameterType = OverloadInferenceTypes.GetByRefInferenceElementType(parameterType);
                argumentType = OverloadInferenceTypes.GetByRefInferenceElementType(argumentType);
            }

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, parameterType, argumentType, substitutions, method, allowIdentityInference: true))
                return null;
        }

        if (offset != arity - explicitTypeArguments.Length)
            InferFromConstraintViews(method, substitutions, compilation, fixedArgs);

        // Produce final type arguments array: fixed args win; otherwise take inferred.
        var finalArgs = new TypeSymbol[arity];
        for (int i = 0; i < arity; i++)
        {
            compilation.ThrowIfCancellationRequested();

            var tp = method.TypeParameters[i];

            if (fixedArgs[i] is { } fixedType)
            {
                finalArgs[i] = OverloadInferenceTypes.NormalizeType(fixedType);
                continue;
            }

            if (!substitutions.TryGetValue(tp, out var inferred2))
                return null;

            finalArgs[i] = OverloadInferenceTypes.NormalizeType(inferred2);
        }

        var immutableArguments = ImmutableArray.CreateRange(finalArgs);
        if (!compilation.SatisfiesMethodConstraints(method, immutableArguments, out constraintFailure))
            return retainConstraintFailureCandidate ? method.Construct(finalArgs) : null;

        return method.Construct(finalArgs);
    }

    private static MethodSymbol? TryConstructMethodWithInference(
        MethodSymbol method,
        BoundExpression? receiver,
        BoundArgument[] arguments,
        bool treatAsExtension,
        MethodTypeInferenceServices compilation,
        out TypeArgumentConstraintFailure? constraintFailure,
        bool retainConstraintFailureCandidate)
    {
        constraintFailure = null;

        var substitutions = new TypeInferenceBounds();
        var parameters = method.Parameters;
        var parameterIndex = 0;

        if (treatAsExtension)
        {
            if (receiver?.Type is null)
                return null;

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, parameters[parameterIndex].Type, receiver.Type, substitutions, method, allowIdentityInference: true))
                return null;

            parameterIndex++;
        }

        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, treatAsExtension, out var mappedArguments, out var paramsArguments, out var paramsParameterIndex))
            return null;

        for (var argumentParameterIndex = parameterIndex; argumentParameterIndex < parameters.Length; argumentParameterIndex++)
        {
            compilation.ThrowIfCancellationRequested();

            if (argumentParameterIndex == paramsParameterIndex && mappedArguments[argumentParameterIndex] is null)
            {
                if (!ParamsArgumentInference.TryInfer(compilation, parameters[argumentParameterIndex], paramsArguments, substitutions, method))
                    return null;

                continue;
            }

            var mapped = mappedArguments[argumentParameterIndex];
            if (mapped is null)
                continue;

            var expression = mapped.Value.Expression;
            if (expression is BoundAddressOfExpression { IsTypeInferredOutArgument: true })
                continue;

            if (expression is BoundFunctionExpression lambda)
            {
                if (!compilation.TryInferFromLambda(parameters[argumentParameterIndex].Type, lambda, substitutions, method))
                    return null;

                continue;
            }

            if (expression is BoundMethodGroupExpression methodGroup)
            {
                if (!compilation.TryInferFromMethodGroup(
                        parameters[argumentParameterIndex].Type,
                        methodGroup,
                        substitutions,
                        method,
                        out constraintFailure))
                    return null;

                continue;
            }

            var argumentType = expression.Type;
            if (argumentType is null || argumentType.TypeKind == TypeKind.Error)
                continue;

            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, parameters[argumentParameterIndex].Type, argumentType, substitutions, method, allowIdentityInference: true))
                return null;
        }

        InferFromConstraintViews(method, substitutions, compilation);

        var inferredArguments = new TypeSymbol[method.TypeParameters.Length];
        for (int i = 0; i < method.TypeParameters.Length; i++)
        {
            compilation.ThrowIfCancellationRequested();

            var typeParameter = method.TypeParameters[i];
            if (!OverloadInferenceTypes.TryGetInferredTypeArgument(typeParameter, substitutions, out var inferred))
                return null;

            inferredArguments[i] = OverloadInferenceTypes.NormalizeType(inferred);
        }

        var immutableArguments = ImmutableArray.CreateRange(inferredArguments);

        if (!compilation.SatisfiesMethodConstraints(method, immutableArguments, out constraintFailure))
            return retainConstraintFailureCandidate ? method.Construct(inferredArguments) : null;

        return method.Construct(inferredArguments);
    }

    private static void InferFromConstraintViews(MethodSymbol method, TypeInferenceBounds substitutions,
        MethodTypeInferenceServices compilation, TypeSymbol?[]? fixedArgs = null)
    {
        // A unique invariant interface view provides exact evidence for a missing
        // parameter. Ambiguous views and parameters already fixed by arguments
        // remain subject to ordinary constraint checking.
        int previousCount;
        do
        {
            previousCount = substitutions.Count;
            if (previousCount >= method.TypeParameters.Length && fixedArgs is null)
                break;
            for (var index = 0; index < method.TypeParameters.Length; index++)
            {
                var parameter = method.TypeParameters[index];
                var actual = fixedArgs?[index];
                if (actual is null && !substitutions.TryGetValue(parameter, out actual))
                    continue;
                foreach (var bound in parameter.ConstraintTypes.OfType<NamedTypeSymbol>())
                {
                    if (bound.TypeKind != TypeKind.Interface || bound.TypeArguments.IsEmpty)
                        continue;

                    // An open receiver exposes interface views through its own constraints.
                    IEnumerable<NamedTypeSymbol> interfaces = actual.AllInterfaces;
                    if (actual is NamedTypeSymbol { TypeKind: TypeKind.Interface } named)
                        interfaces = interfaces.Prepend(named);
                    var views = interfaces
                        .Where(view => SymbolEqualityComparer.Default.Equals(view.OriginalDefinition, bound.OriginalDefinition))
                        .Distinct<NamedTypeSymbol>(SymbolEqualityComparer.Default).Take(2).ToArray();
                    if (views is not [var view])
                        continue;

                    for (int slot = 0; slot < bound.TypeArguments.Length; slot++)
                    {
                        if (bound.TypeParameters[slot].Variance == VarianceKind.None &&
                            bound.TypeArguments[slot] is TypeParameterSymbol missing &&
                            method.TypeParameters.Contains(missing, SymbolEqualityComparer.Default) &&
                            !substitutions.ContainsKey(missing))
                            substitutions.AddBound(compilation, missing, view.TypeArguments[slot], TypeInferenceBounds.BoundKind.Exact);
                    }
                }
            }
        } while (substitutions.Count > previousCount);
    }

}
