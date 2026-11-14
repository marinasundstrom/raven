using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal static partial class AnalyzerOptionUtilities
{
    private static readonly char[] Separators = [';', ',', ' '];

    public static ImmutableHashSet<string> ParseAnalyzerNameSet(string? value)
    {
        if (string.IsNullOrWhiteSpace(value))
            return EmptyAnalyzerNameSet();

        return ParseAnalyzerNameSet(value.Split(Separators, StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries));
    }

    public static ImmutableHashSet<string> ParseAnalyzerNameSet(IEnumerable<string>? values)
    {
        if (values is null)
            return EmptyAnalyzerNameSet();

        return values
            .Where(static value => !string.IsNullOrWhiteSpace(value))
            .Select(static value => value.Trim())
            .ToImmutableHashSet(StringComparer.OrdinalIgnoreCase);
    }

    public static string FormatAnalyzerNameSet(IEnumerable<string> values)
        => string.Join(";", ParseAnalyzerNameSet(values).OrderBy(static value => value, StringComparer.OrdinalIgnoreCase));

    private static ImmutableHashSet<string> EmptyAnalyzerNameSet()
        => ImmutableHashSet<string>.Empty.WithComparer(StringComparer.OrdinalIgnoreCase);
}
