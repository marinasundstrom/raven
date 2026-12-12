using System;
using System.Collections.Immutable;
using System.IO;

namespace Raven.CodeAnalysis;

public static class RavenFileExtensions
{
    public const string Raven = ".rvn";
    public const string LegacyRaven = ".rav";
    public const string Project = ".rvnproj";

    public static readonly ImmutableArray<string> All = ImmutableArray.Create(Raven, LegacyRaven);

    public static bool HasRavenExtension(string path)
    {
        ArgumentNullException.ThrowIfNull(path);
        var extension = Path.GetExtension(path.AsSpan());
        foreach (var candidate in All)
        {
            if (extension.Equals(candidate.AsSpan(), StringComparison.OrdinalIgnoreCase))
                return true;
        }

        return false;
    }

    public static bool HasProjectExtension(string path)
    {
        ArgumentNullException.ThrowIfNull(path);
        return Path.GetExtension(path.AsSpan()).Equals(Project.AsSpan(), StringComparison.OrdinalIgnoreCase);
    }
}
