using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal readonly struct OverloadResolutionResult
{
    public OverloadResolutionResult(MethodSymbol? method)
        : this(method, ImmutableArray<MethodSymbol>.Empty, null, null)
    {
    }

    internal OverloadResolutionResult(MethodSymbol? method, TypeArgumentConstraintFailure? constraintFailure)
        : this(method, ImmutableArray<MethodSymbol>.Empty, constraintFailure, null)
    {
    }

    internal OverloadResolutionResult(
        MethodSymbol? method,
        TypeArgumentConstraintFailure? constraintFailure,
        MethodSymbol? constraintFailureCandidate)
        : this(method, ImmutableArray<MethodSymbol>.Empty, constraintFailure, constraintFailureCandidate)
    {
    }

    private OverloadResolutionResult(
        MethodSymbol? method,
        ImmutableArray<MethodSymbol> ambiguousCandidates,
        TypeArgumentConstraintFailure? constraintFailure,
        MethodSymbol? constraintFailureCandidate)
    {
        Method = method;
        AmbiguousCandidates = ambiguousCandidates;
        ConstraintFailure = constraintFailure;
        ConstraintFailureCandidate = constraintFailureCandidate;
    }

    public MethodSymbol? Method { get; }

    public ImmutableArray<MethodSymbol> AmbiguousCandidates { get; }

    public TypeArgumentConstraintFailure? ConstraintFailure { get; }

    public MethodSymbol? ConstraintFailureCandidate { get; }

    public bool Success => Method is not null && !IsAmbiguous;

    public bool IsAmbiguous => !AmbiguousCandidates.IsDefaultOrEmpty && AmbiguousCandidates.Length > 0;

    public static OverloadResolutionResult Ambiguous(ImmutableArray<MethodSymbol> candidates)
    {
        if (candidates.IsDefault)
            candidates = ImmutableArray<MethodSymbol>.Empty;

        return new OverloadResolutionResult(null, candidates, null, null);
    }
}

internal readonly record struct TypeArgumentConstraintFailure(
    string TypeArgument,
    string Constraint,
    string TypeParameter,
    string GenericName)
{
    internal AssociatedArgumentMismatch? AssociatedMismatch { get; init; }
}

internal readonly record struct AssociatedArgumentMismatch(string Expected, string Receiver, string Member, string Supplied);
