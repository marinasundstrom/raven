using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// Pure numeric coverage; the caller owns structural catch-all semantics.
internal static class NumericPatternCoverage
{
    public static ImmutableArray<string> GetMissingCases(
        TypeSymbol scrutineeType,
        ImmutableArray<BoundMatchArm> arms,
        NumericInterval domain,
        MatchExhaustivenessOptions options,
        Func<TypeSymbol, BoundPattern, bool> isCatchAllPattern)
    {
        // Start with the full domain as the uncovered region.
        var coverage = new NumericMatchCoverage(domain);

        foreach (var arm in arms)
        {
            if (coverage.IsComplete)
                break;

            if (!BoundNodeFacts.MatchArmGuardGuaranteesMatch(arm.Guard))
                continue;

            if (options.IgnoreCatchAllPatterns && isCatchAllPattern(scrutineeType, arm.Pattern))
                continue;

            // If any arm's pattern cannot be expressed as intervals, fall back to
            // catch-all check (existing behavior).
            if (!TryGetPatternIntervals(arm.Pattern, domain, out var covered))
            {
                // If catch-all, return empty (exhaustive)
                if (isCatchAllPattern(scrutineeType, arm.Pattern))
                    return ImmutableArray<string>.Empty;

                // Otherwise, we can't reason — fall back to requiring a catch-all.
                var hasCatchAll = arms.Any(a => BoundNodeFacts.MatchArmGuardGuaranteesMatch(a.Guard) && isCatchAllPattern(scrutineeType, a.Pattern));
                var hasCatchAllIgnoringOption = hasCatchAll && !options.IgnoreCatchAllPatterns;
                return hasCatchAllIgnoringOption ? ImmutableArray<string>.Empty : ImmutableArray.Create("_");
            }

            foreach (var interval in covered)
                coverage.Cover(interval);
        }

        return coverage.GetMissingCases(scrutineeType.SpecialType == SpecialType.System_Char);
    }

    /// <summary>
    /// Tries to extract a list of numeric intervals that a pattern covers, given a domain.
    /// Returns false if the pattern cannot be expressed as intervals (e.g., it's a type pattern).
    /// </summary>
    private static bool TryGetPatternIntervals(
        BoundPattern pattern,
        NumericInterval domain,
        out IReadOnlyList<NumericInterval> intervals)
    {
        intervals = Array.Empty<NumericInterval>();

        switch (pattern)
        {
            case BoundGuardedPattern guarded:
                {
                    if (!BoundNodeFacts.MatchArmGuardGuaranteesMatch(guarded.GuardExpression) ||
                        !TryGetPatternIntervals(guarded.Pattern, domain, out var patternIntervals))
                    {
                        return false;
                    }

                    if (guarded.GuardPattern is null)
                    {
                        intervals = patternIntervals;
                        return true;
                    }

                    if (!TryGetPatternIntervals(guarded.GuardPattern, domain, out var guardIntervals))
                        return false;

                    intervals = NumericPatternIntervals.Intersect(patternIntervals, guardIntervals);
                    return true;
                }
            case BoundDiscardPattern:
            case BoundDeclarationPattern { Designator: BoundDiscardDesignator }:
                intervals = new[] { domain };
                return true;

            case BoundRangePattern range:
                {
                    var low = domain.Low;
                    if (range.LowerBound is not null &&
                        !TryExtractNumericValue(range.LowerBound, out low))
                    {
                        return false;
                    }

                    var high = domain.High;

                    if (range.UpperBound is not null)
                    {
                        if (!TryExtractNumericValue(range.UpperBound, out var hi))
                            return false;
                        high = range.IsUpperExclusive ? hi - 1 : hi;
                    }

                    intervals = NumericPatternIntervals.Range(domain, low, high);
                    return true;
                }

            case BoundComparisonPattern comparison:
                {
                    if (!TryExtractNumericValue(comparison.Value, out var v))
                        return false;

                    return NumericPatternIntervals.TryCompare(domain, comparison.Operator, v, out intervals);
                }

            case BoundConstantPattern constant:
                {
                    if (!NumericInterval.TryGetValue(constant.ConstantValue, out var v))
                        return false;
                    intervals = NumericPatternIntervals.Range(domain, v, v);
                    return true;
                }

            case BoundOrPattern or:
                {
                    if (!TryGetPatternIntervals(or.Left, domain, out var leftIntervals))
                        return false;
                    if (!TryGetPatternIntervals(or.Right, domain, out var rightIntervals))
                        return false;
                    var combined = new List<NumericInterval>(leftIntervals);
                    combined.AddRange(rightIntervals);
                    intervals = combined;
                    return true;
                }

            case BoundAndPattern and:
                {
                    if (!TryGetPatternIntervals(and.Left, domain, out var leftIntervals))
                        return false;
                    if (!TryGetPatternIntervals(and.Right, domain, out var rightIntervals))
                        return false;
                    intervals = NumericPatternIntervals.Intersect(leftIntervals, rightIntervals);
                    return true;
                }

            case BoundNotPattern not:
                {
                    if (!TryGetPatternIntervals(not.Pattern, domain, out var inner))
                        return false;
                    intervals = NumericMatchCoverage.Complement(domain, inner);
                    return true;
                }

            default:
                return false;
        }
    }

    private static bool TryExtractNumericValue(BoundExpression expr, out Int128 value)
        => NumericInterval.TryGetValue(expr switch
        {
            BoundLiteralExpression literal => literal.Value,
            BoundConstantPattern constant => constant.ConstantValue,
            BoundFieldAccess field => field.Field.GetConstantValue(),
            BoundMemberAccessExpression { Member: FieldSymbol field } => field.GetConstantValue(),
            _ => null
        }, out value);

}
