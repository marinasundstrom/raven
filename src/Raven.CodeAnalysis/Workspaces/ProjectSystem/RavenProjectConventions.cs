using System;
using System.IO;
using System.Linq;

namespace Raven.CodeAnalysis;

public class RavenProjectConventions
{
    private static readonly char[] s_invalidFileNameChars = Path.GetInvalidFileNameChars();

    public static RavenProjectConventions Default { get; } = new();

    public virtual string DefaultConfiguration => "Debug";

    public virtual string NormalizeConfiguration(string? configuration)
    {
        var candidate = configuration?.Trim() ?? string.Empty;
        if (candidate.IndexOfAny(s_invalidFileNameChars) >= 0)
            candidate = new string(candidate.Where(c => Array.IndexOf(s_invalidFileNameChars, c) < 0).ToArray());

        return candidate is "" or "." or ".." ? DefaultConfiguration : candidate;
    }

    public virtual bool IsImplicitSourceFile(string projectDirectory, string filePath)
    {
        if (!Path.GetExtension(filePath.AsSpan()).Equals(RavenFileExtensions.Raven.AsSpan(), StringComparison.OrdinalIgnoreCase))
            return false;

        var relative = Path.GetRelativePath(projectDirectory, filePath);
        if (Path.IsPathRooted(relative))
            return false;

        var remaining = relative.AsSpan();
        while (true)
        {
            var separator = remaining.IndexOfAny(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
            if (separator < 0)
                return true;

            var segment = remaining.Slice(0, separator);
            if (IsExcludedDirectory(segment))
                return false;

            remaining = remaining.Slice(separator + 1);
        }
    }

    internal static bool IsExcludedDirectory(ReadOnlySpan<char> name) =>
        name.StartsWith(".".AsSpan(), StringComparison.Ordinal) ||
        name.Equals("obj".AsSpan(), StringComparison.OrdinalIgnoreCase) ||
        name.Equals("bin".AsSpan(), StringComparison.OrdinalIgnoreCase);

    public virtual string GetGeneratedSourceDirectory(string projectDirectory, string? configuration)
    {
        var normalizedConfiguration = NormalizeConfiguration(configuration);
        return Path.Combine(projectDirectory, "obj", normalizedConfiguration, "raven", "generated");
    }

    public virtual string GetTargetFrameworkAttributeFileName(string projectName)
        => $"{projectName}.TargetFrameworkAttribute.g{RavenFileExtensions.Raven}";

    public virtual string GetPreludeFileName(string projectName)
        => $"{projectName}.Prelude.g{RavenFileExtensions.Raven}";
}
