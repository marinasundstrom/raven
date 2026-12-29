using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class UnionFieldUtilities
{
    internal const string TagFieldName = "<Tag>";
    internal const int TagFieldOffset = 0;
    internal const int PayloadFieldOffset = 8;

    internal static string GetPayloadFieldName(string caseName)
        => $"<{caseName}Payload>";

    internal static bool IsTagFieldName(string name)
        => MatchEnd(name, name.Length, "Tag") == 0;

    internal static bool IsPayloadFieldName(string name)
        => MatchEnd(name, name.Length, "Payload") >= 0;

    // Compare legacy spellings without allocating a normalized string for every field.
    private static int MatchEnd(string name, int end, string expected)
    {
        var remaining = expected.Length;
        while (end > 0)
        {
            var ch = name[end - 1];
            if (ch is not ('<' or '>' or '_'))
            {
                if (remaining == 0)
                    break;
                if (ch != expected[--remaining])
                    return -1;
            }
            end--;
        }
        return remaining == 0 ? end : -1;
    }

    internal static FieldSymbol? TryGetPayloadField(NamedTypeSymbol unionType, UnionCaseTypeSymbol caseSymbol)
    {
        var caseName = caseSymbol.Name;
        var target = GetPayloadFieldName(caseName);
        var normalized = NormalizeFieldName(caseName);
        FieldSymbol? legacy = null;
        FieldSymbol? fallback = null;
        foreach (var field in unionType.GetMembers().OfType<FieldSymbol>())
        {
            var name = field.Name;
            if (name == target)
                return field;
            if (legacy is not null)
                continue;

            var end = MatchEnd(name, name.Length, "Payload");
            if (end < 0)
                continue;

            fallback ??= field;
            if (MatchEnd(name, end, normalized) == 0)
                legacy = field;
        }
        return legacy ?? fallback;
    }

    internal static FieldSymbol? TryGetAnyPayloadField(NamedTypeSymbol unionType)
        => unionType.GetMembers()
            .OfType<FieldSymbol>()
            .FirstOrDefault(field => IsPayloadFieldName(field.Name));

    internal static FieldSymbol GetRequiredPayloadField(NamedTypeSymbol unionType, UnionCaseTypeSymbol caseSymbol)
    {
        return TryGetPayloadField(unionType, caseSymbol)
            ?? throw new InvalidOperationException($"Union '{unionType.Name}' is missing backing field for case '{caseSymbol.Name}'.");
    }

    internal static string NormalizeFieldName(string name)
        => name.Replace("<", "").Replace(">", "").Replace("_", "");
}
