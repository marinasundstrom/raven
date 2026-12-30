namespace Raven.CodeAnalysis;

internal interface MethodGroupInferenceServices : TypeInferenceMatchingServices
{
    bool UsesStructuralFunctions { get; }

    MethodSymbol? InferCandidate(MethodSymbol candidate, BoundArgument[] arguments, out TypeArgumentConstraintFailure? constraintFailure);
}
