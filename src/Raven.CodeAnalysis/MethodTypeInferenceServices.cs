using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface MethodTypeInferenceServices : ParamsInferenceServices
{
    bool HasExtensionReceiver(MethodSymbol method);

    void ThrowIfCancellationRequested();

    bool SatisfiesMethodConstraints(MethodSymbol method, ImmutableArray<TypeSymbol> typeArguments, out TypeArgumentConstraintFailure? constraintFailure);

    bool TryInferFromLambda(TypeSymbol parameterType, BoundFunctionExpression lambda, TypeInferenceBounds substitutions, MethodSymbol? inferenceMethod);

    bool TryInferFromMethodGroup(TypeSymbol parameterType, BoundMethodGroupExpression methodGroup, TypeInferenceBounds substitutions,
        MethodSymbol? inferenceMethod, out TypeArgumentConstraintFailure? constraintFailure);
}
