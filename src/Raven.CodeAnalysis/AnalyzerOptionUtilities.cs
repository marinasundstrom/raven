using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static partial class AnalyzerOptionUtilities
{
    public static bool IsAnalyzerDisabled(Type analyzerType, ImmutableHashSet<string> disabledAnalyzers)
    {
        if (disabledAnalyzers.IsEmpty)
            return false;

        if (disabledAnalyzers.Contains(analyzerType.Name) ||
            disabledAnalyzers.Contains(analyzerType.FullName ?? string.Empty))
        {
            return true;
        }

        return analyzerType.Name is nameof(Diagnostics.UnusedLocalAnalyzer) or nameof(Diagnostics.UnusedParameterAnalyzer) &&
               disabledAnalyzers.Contains(nameof(Diagnostics.UnusedVariableAnalyzer));
    }

    public static bool IsAnalyzerEnabled(
        Type analyzerType,
        ImmutableHashSet<string> enabledAnalyzers,
        string? category = null)
    {
        if (enabledAnalyzers.IsEmpty)
            return false;

        if (enabledAnalyzers.Contains("*") ||
            enabledAnalyzers.Contains("all") ||
            enabledAnalyzers.Contains(analyzerType.Name) ||
            enabledAnalyzers.Contains(analyzerType.FullName ?? string.Empty) ||
            (category is not null && enabledAnalyzers.Contains($"category:{category}")))
        {
            return true;
        }

        return analyzerType.Name is nameof(Diagnostics.UnusedLocalAnalyzer) or nameof(Diagnostics.UnusedParameterAnalyzer) &&
               enabledAnalyzers.Contains(nameof(Diagnostics.UnusedVariableAnalyzer));
    }

}
