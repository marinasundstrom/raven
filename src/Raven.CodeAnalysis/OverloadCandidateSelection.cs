using System;
using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal readonly record struct ApplicableOverloadCandidate(MethodSymbol Method, int Score, bool IsExtension, bool Expanded);

internal static class OverloadCandidateSelection
{
    internal static ApplicableOverloadCandidate? Select(IReadOnlyList<ApplicableOverloadCandidate> applicableCandidates,
        OverloadCandidateSelectionServices services, out ImmutableArray<MethodSymbol> ambiguousCandidates)
    {
        var candidates = PruneApplicableCandidatesByPriority(applicableCandidates, services);
        var survivors = new List<ApplicableOverloadCandidate>();
        foreach (var candidate in candidates)
        {
            services.ThrowIfCancellationRequested();
            var dominated = false;
            foreach (var other in candidates)
            {
                services.ThrowIfCancellationRequested();
                if (IsBetter(other, candidate, services))
                {
                    dominated = true;
                    break;
                }
            }
            if (!dominated)
                survivors.Add(candidate);
        }

        // A cyclic comparison must remain ambiguous, never manufacture a winner.
        IReadOnlyList<ApplicableOverloadCandidate> remaining = survivors.Count > 0 ? survivors : candidates;
        var distinct = ImmutableArray.CreateBuilder<MethodSymbol>();
        foreach (var candidate in remaining)
            AddCandidateIfMissing(distinct, candidate.Method, services);

        ambiguousCandidates = distinct.Count > 1 ? distinct.ToImmutable() : ImmutableArray<MethodSymbol>.Empty;
        return remaining.Count == 0 ? null : remaining[0];
    }

    private static bool IsBetter(ApplicableOverloadCandidate candidate, ApplicableOverloadCandidate current,
        OverloadCandidateSelectionServices services)
    {
        if (candidate.Score != current.Score)
            return candidate.Score < current.Score;
        if (candidate.IsExtension != current.IsExtension)
            return !candidate.IsExtension;
        if (candidate.Expanded != current.Expanded)
            return !candidate.Expanded;
        if (SymbolEqualityComparer.Default.Equals(candidate.Method, current.Method))
            return false;
        return services.IsMoreSpecific(candidate.Method, current.Method) &&
            !services.IsMoreSpecific(current.Method, candidate.Method);
    }

    private static IReadOnlyList<ApplicableOverloadCandidate> PruneApplicableCandidatesByPriority(
        IReadOnlyList<ApplicableOverloadCandidate> candidates,
        OverloadCandidateSelectionServices services)
    {
        if (candidates.Count <= 1)
            return candidates;

        var maxPriorityByGroup = new Dictionary<OverloadPriorityGroupKey, int>();

        foreach (var candidate in candidates)
        {
            services.ThrowIfCancellationRequested();

            var group = GetOverloadPriorityGroup(candidate.Method, candidate.IsExtension, services);
            var priority = services.GetPriority(candidate.Method);

            if (!maxPriorityByGroup.TryGetValue(group, out var current) || priority > current)
                maxPriorityByGroup[group] = priority;
        }

        var pruned = new List<ApplicableOverloadCandidate>(candidates.Count);

        foreach (var candidate in candidates)
        {
            services.ThrowIfCancellationRequested();

            var group = GetOverloadPriorityGroup(candidate.Method, candidate.IsExtension, services);
            var priority = services.GetPriority(candidate.Method);

            if (maxPriorityByGroup.TryGetValue(group, out var maxPriority) && priority == maxPriority)
                pruned.Add(candidate);
        }

        return pruned;
    }

    private static OverloadPriorityGroupKey GetOverloadPriorityGroup(MethodSymbol method, bool isExtension, OverloadCandidateSelectionServices services)
        => new OverloadPriorityGroupKey(isExtension, isExtension ? null : services.GetDeclaringTypeIdentity(method));

    private readonly record struct OverloadPriorityGroupKey(bool IsExtension, string? DeclaringType);

    private static void AddCandidateIfMissing(ImmutableArray<MethodSymbol>.Builder builder, MethodSymbol candidate, OverloadCandidateSelectionServices services)
    {
        var identity = services.GetLookupIdentity(candidate);
        foreach (var existing in builder)
        {
            if (string.Equals(services.GetLookupIdentity(existing), identity, StringComparison.Ordinal))
                return;
        }
        builder.Add(candidate);
    }
}
