using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static class OverloadResolution
{
    internal static OverloadResolutionResult Resolve(IEnumerable<MethodSymbol> methods, BoundArgument[] arguments,
        BoundExpression? receiver, SyntaxNode? callSyntax, ImmutableArray<TypeSymbol> explicitTypeArguments,
        OverloadResolutionServices services)
    {
        var explicitArguments = explicitTypeArguments;
        var logger = services.Logger;
        List<OverloadCandidateLog>? candidateLogs = logger is null ? null : new();

        if (explicitArguments.IsDefault)
            explicitArguments = ImmutableArray<TypeSymbol>.Empty;

        TypeArgumentConstraintFailure? constraintFailure = null;
        MethodSymbol? constraintFailureCandidate = null;
        var applicableCandidates = new List<ApplicableOverloadCandidate>();

        foreach (var candidate in DistinctCandidates(methods, services))
        {
            services.ThrowIfCancellationRequested();

            var candidateStatus = OverloadCandidateStatus.Applicable;
            int? candidateScore = null;
            MethodSymbol? constructed = null;
            List<OverloadArgumentComparisonLog>? candidateComparisons = logger is null ? null : new();
            var method = services.InferCandidate(
                candidate,
                receiver,
                arguments,
                explicitTypeArguments: !explicitArguments.IsDefaultOrEmpty
                    ? explicitArguments
                    : services.GetExplicitTypeArguments(callSyntax),
                constraintFailure: out var candidateConstraintFailure);
            if (method is null)
            {
                candidateStatus = OverloadCandidateStatus.TypeInferenceFailed;
                constraintFailure ??= candidateConstraintFailure;
                RecordCandidate(candidate, constructed, candidateStatus, candidateScore, isExtension: false, candidateComparisons);
                continue;
            }

            constructed = method;
            if (candidateConstraintFailure is not null)
            {
                constraintFailure ??= candidateConstraintFailure;
                constraintFailureCandidate ??= method;
                candidateStatus = OverloadCandidateStatus.TypeInferenceFailed;
                RecordCandidate(candidate, constructed, candidateStatus, candidateScore, isExtension: false, candidateComparisons);
                continue;
            }

            var parameters = method.Parameters;
            var treatAsExtension = method.IsExtensionMethod && receiver is not null;
            var providedCount = arguments.Length + (treatAsExtension ? 1 : 0);

            if (!HasSufficientArguments(parameters, providedCount))
            {
                candidateStatus = OverloadCandidateStatus.InsufficientArguments;
                RecordCandidate(candidate, constructed, candidateStatus, candidateScore, treatAsExtension, candidateComparisons);
                continue;
            }

            services.ThrowIfCancellationRequested();

            if (!services.TryMatch(method, arguments, receiver, treatAsExtension, candidateComparisons, out var score, out var expanded))
            {
                candidateStatus = OverloadCandidateStatus.ArgumentMismatch;
                RecordCandidate(candidate, constructed, candidateStatus, candidateScore, treatAsExtension, candidateComparisons);
                continue;
            }

            candidateScore = score;
            RecordCandidate(candidate, constructed, candidateStatus, candidateScore, treatAsExtension, candidateComparisons);
            applicableCandidates.Add(new ApplicableOverloadCandidate(method, score, treatAsExtension, expanded));
        }

        var best = OverloadCandidateSelection.Select(applicableCandidates,
            services, out var ambiguousCandidates);

        if (logger is not null && candidateLogs is not null)
        {
            var resolvedCandidates = MarkCandidates(candidateLogs, best?.Method, ambiguousCandidates);
            var argumentLogs = CreateArgumentLogs(arguments);

            logger.Log(new OverloadResolutionLogEntry(
                callSyntax,
                receiver?.Type,
                argumentLogs,
                resolvedCandidates,
                best?.Method,
                ambiguousCandidates));
        }

        if (!ambiguousCandidates.IsDefaultOrEmpty)
            return OverloadResolutionResult.Ambiguous(ambiguousCandidates);

        return new OverloadResolutionResult(best?.Method, constraintFailure, constraintFailureCandidate);

        void RecordCandidate(
            MethodSymbol original,
            MethodSymbol? constructedMethod,
            OverloadCandidateStatus status,
            int? score,
            bool isExtension,
            List<OverloadArgumentComparisonLog>? comparisons)
        {
            if (candidateLogs is null)
                return;

            candidateLogs.Add(new OverloadCandidateLog(
                original,
                constructedMethod,
                status,
                score,
                isExtension,
                IsBest: false,
                IsAmbiguous: false,
                comparisons is null
                    ? ImmutableArray<OverloadArgumentComparisonLog>.Empty
                    : comparisons.ToImmutableArray()));
        }
    }

    private static ImmutableArray<OverloadCandidateLog> MarkCandidates(
        List<OverloadCandidateLog> candidates,
        MethodSymbol? best,
        ImmutableArray<MethodSymbol> ambiguous)
    {
        if (candidates.Count == 0)
            return ImmutableArray<OverloadCandidateLog>.Empty;

        var builder = ImmutableArray.CreateBuilder<OverloadCandidateLog>(candidates.Count);

        foreach (var candidate in candidates)
        {
            var constructed = candidate.ConstructedMethod ?? candidate.OriginalMethod;
            var isBest = best is not null && SymbolEqualityComparer.Default.Equals(constructed, best);
            var isAmbiguous = !ambiguous.IsDefaultOrEmpty && ambiguous.Any(a => SymbolEqualityComparer.Default.Equals(a, constructed));

            builder.Add(candidate with { IsBest = isBest, IsAmbiguous = isAmbiguous });
        }

        return builder.ToImmutable();
    }

    private static ImmutableArray<OverloadArgumentLog> CreateArgumentLogs(IReadOnlyList<BoundArgument> arguments)
    {
        if (arguments.Count == 0)
            return ImmutableArray<OverloadArgumentLog>.Empty;

        var builder = ImmutableArray.CreateBuilder<OverloadArgumentLog>(arguments.Count);

        foreach (var argument in arguments)
        {
            builder.Add(new OverloadArgumentLog(
                argument.Name,
                argument.RefKind,
                argument.Type,
                argument.Syntax));
        }

        return builder.ToImmutable();
    }

    private static IEnumerable<MethodSymbol> DistinctCandidates(IEnumerable<MethodSymbol> methods, OverloadResolutionServices services)
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);

        foreach (var method in methods)
        {
            if (!seen.Add(services.GetLookupIdentity(method)))
                continue;

            yield return method;
        }
    }

    private static bool HasSufficientArguments(ImmutableArray<ParameterSymbol> parameters, int providedCount)
    {
        var hasParamsParameter = parameters.Length > 0 && parameters[^1].IsVarParams;
        if (!hasParamsParameter && providedCount > parameters.Length)
            return false;

        var required = GetRequiredParameterCount(parameters);
        return providedCount >= required;
    }

    private static int GetRequiredParameterCount(ImmutableArray<ParameterSymbol> parameters)
    {
        var required = parameters.Length;
        while (required > 0 &&
               (parameters[required - 1].HasExplicitDefaultValue || parameters[required - 1].IsVarParams))
            required--;

        return required;
    }

}
