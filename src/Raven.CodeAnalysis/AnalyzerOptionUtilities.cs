using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static partial class AnalyzerOptionUtilities
{
    public static bool IsAnalyzerDisabled(Type analyzerType, ImmutableHashSet<string> disabledAnalyzers)
        => !disabledAnalyzers.IsEmpty && MatchesAnalyzerName(analyzerType, disabledAnalyzers);

    public static bool IsAnalyzerEnabled(
        Type analyzerType,
        ImmutableHashSet<string> enabledAnalyzers,
        string? category = null)
    {
        if (enabledAnalyzers.IsEmpty)
            return false;

        return enabledAnalyzers.Contains("*") ||
               enabledAnalyzers.Contains("all") ||
               MatchesAnalyzerName(analyzerType, enabledAnalyzers) ||
               (category is not null && enabledAnalyzers.Contains($"category:{category}"));
    }

    private static bool MatchesAnalyzerName(Type analyzerType, ImmutableHashSet<string> names)
    {
        var name = analyzerType.Name;
        if (names.Contains(name) || names.Contains(analyzerType.FullName ?? string.Empty))
            return true;

        return name is nameof(Diagnostics.UnusedLocalAnalyzer) or nameof(Diagnostics.UnusedParameterAnalyzer) &&
               names.Contains(nameof(Diagnostics.UnusedVariableAnalyzer));
    }
}
