using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface OverloadResolutionServices : OverloadCandidateSelectionServices
{
    IOverloadResolutionLogger? Logger { get; }

    ImmutableArray<TypeSymbol> GetExplicitTypeArguments(SyntaxNode? callSyntax);

    MethodSymbol? InferCandidate(MethodSymbol candidate, BoundExpression? receiver, BoundArgument[] arguments,
        ImmutableArray<TypeSymbol> explicitTypeArguments, out TypeArgumentConstraintFailure? constraintFailure);

    bool TryMatch(MethodSymbol method, BoundArgument[] arguments, BoundExpression? receiver, bool treatAsExtension,
        List<OverloadArgumentComparisonLog>? comparisons, out int score, out bool expanded);
}
