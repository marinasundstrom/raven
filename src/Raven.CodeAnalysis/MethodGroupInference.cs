using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MethodGroupInference
{
    internal static bool TryInfer(
        MethodGroupInferenceServices compilation,
        TypeSymbol parameterType,
        BoundMethodGroupExpression methodGroup,
        TypeInferenceBounds substitutions,
        MethodSymbol? inferenceMethod,
        out TypeArgumentConstraintFailure? constraintFailure)
    {
        constraintFailure = null;

        if (compilation.UsesStructuralFunctions && parameterType is TypeParameterSymbol parameter &&
            parameter.ConstraintKind.HasFlag(TypeParameterConstraintKind.FunctionType) &&
            methodGroup.DelegateType is StructuralFunctionTypeSymbol naturalFunction)
            return TypeInferenceMatcher.TryInferFromTypes(compilation, parameterType, naturalFunction, substitutions, inferenceMethod);

        // Method groups only participate in inference when the target parameter is a delegate type.
        if (parameterType is not NamedTypeSymbol delegateType ||
            delegateType.TypeKind != TypeKind.Delegate)
        {
            return true;
        }

        var invoke = delegateType.GetDelegateInvokeMethod();
        if (invoke is null)
            return true;

        var candidates = methodGroup.Methods;
        if (candidates.IsDefaultOrEmpty)
            return false;

        foreach (var candidate in candidates)
        {
            if (candidate is null)
                continue;

            var constructedCandidate = TryConstructCandidate(
                candidate,
                invoke,
                compilation,
                substitutions,
                out var candidateConstraintFailure);
            if (constructedCandidate is null)
            {
                constraintFailure ??= candidateConstraintFailure;
                continue;
            }

            if (constructedCandidate.Parameters.Length != invoke.Parameters.Length)
                continue;

            // Backtrackable inference: try candidate against a copy, then commit.
            var temp = new TypeInferenceBounds(substitutions);

            var ok = true;

            for (int i = 0; i < invoke.Parameters.Length; i++)
            {
                var expectedParam = invoke.Parameters[i];
                var candidateParam = constructedCandidate.Parameters[i];

                // Ref-kind mismatch cannot be bridged by conversions.
                if (expectedParam.RefKind != candidateParam.RefKind)
                {
                    ok = false;
                    break;
                }

                if (!TypeInferenceMatcher.TryInferFromTypes(compilation, expectedParam.Type, candidateParam.Type, temp, inferenceMethod, TypeInferenceBounds.BoundKind.Upper))
                {
                    ok = false;
                    break;
                }
            }

            if (!ok)
                continue;

            // Unify return types as well so we can infer TResult from a method group like `Compute`.
            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, invoke.ReturnType, constructedCandidate.ReturnType, temp, inferenceMethod))
                continue;

            // A method group adapts to the delegate signature selected by the other
            // arguments. It may fill still-unbound type parameters, but it must not
            // widen an inference already established by an ordinary argument. The
            // final applicability pass validates the adapted method group against
            // the resulting delegate type.
            temp.PreserveExistingFrom(substitutions);

            // Commit inferred substitutions and their bounds.
            substitutions.ReplaceWith(temp);

            return true;
        }

        // No candidate could be used to infer the delegate conversion.
        return false;
    }

    internal static MethodSymbol? TryConstructCandidate(
        MethodSymbol candidate,
        MethodSymbol delegateInvoke,
        MethodGroupInferenceServices compilation,
        IReadOnlyDictionary<TypeParameterSymbol, TypeSymbol>? knownTargetSubstitutions,
        out TypeArgumentConstraintFailure? constraintFailure)
    {
        constraintFailure = null;

        if (!candidate.IsGenericMethod || candidate.TypeParameters.IsDefaultOrEmpty)
            return candidate;

        if (candidate.Parameters.Length != delegateInvoke.Parameters.Length)
            return null;

        var arguments = new BoundArgument[delegateInvoke.Parameters.Length];
        for (var i = 0; i < delegateInvoke.Parameters.Length; i++)
        {
            var delegateParameter = delegateInvoke.Parameters[i];
            var parameterType = knownTargetSubstitutions is null
                ? delegateParameter.Type
                : OverloadInferenceTypes.SubstituteType(delegateParameter.Type, knownTargetSubstitutions);
            arguments[i] = new BoundArgument(
                new BoundDefaultValueExpression(parameterType),
                delegateParameter.RefKind,
                Name: null);
        }

        return compilation.InferCandidate(candidate, arguments, out constraintFailure);
    }
}
