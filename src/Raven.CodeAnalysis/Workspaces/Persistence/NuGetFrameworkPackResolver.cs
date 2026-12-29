using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Text.Json;

namespace Raven.CodeAnalysis;

internal static class NuGetFrameworkPackResolver
{
    internal static ImmutableArray<string> Resolve(
        JsonElement root, string targetFramework, IEnumerable<string> dotnetRoots)
    {
        if (!root.TryGetProperty("project", out var projectElement) || projectElement.ValueKind != JsonValueKind.Object)
            return ImmutableArray<string>.Empty;
        if (!projectElement.TryGetProperty("frameworks", out var frameworksElement) || frameworksElement.ValueKind != JsonValueKind.Object)
            return ImmutableArray<string>.Empty;

        var frameworkKey = frameworksElement.EnumerateObject()
            .Select(static x => x.Name)
            .FirstOrDefault(name => string.Equals(name, targetFramework, StringComparison.OrdinalIgnoreCase)
                || name.StartsWith(targetFramework + "/", StringComparison.OrdinalIgnoreCase));
        if (frameworkKey is null)
            return ImmutableArray<string>.Empty;

        var frameworkNode = frameworksElement.GetProperty(frameworkKey);
        var requestedPackIds = new List<(string PackId, string SharedFrameworkName, string? Version)>();
        var resolved = ImmutableArray.CreateBuilder<string>();

        if (frameworkNode.TryGetProperty("downloadDependencies", out var downloadDependencies) &&
            downloadDependencies.ValueKind == JsonValueKind.Array)
        {
            foreach (var dep in downloadDependencies.EnumerateArray())
            {
                var name = dep.TryGetProperty("name", out var nameElement) ? nameElement.GetString() : null;
                var versionRange = dep.TryGetProperty("version", out var versionElement) ? versionElement.GetString() : null;
                if (string.IsNullOrWhiteSpace(name) || string.IsNullOrWhiteSpace(versionRange))
                    continue;
                if (!name.EndsWith(".Ref", StringComparison.OrdinalIgnoreCase))
                    continue;

                var version = NormalizeVersionRange(versionRange);
                if (string.IsNullOrWhiteSpace(version))
                    continue;
                var sharedFrameworkName = name[..^4];
                if (string.Equals(sharedFrameworkName, "Microsoft.NETCore.App", StringComparison.OrdinalIgnoreCase))
                    continue;

                requestedPackIds.Add((name, sharedFrameworkName, version));
            }
        }

        // Newer SDKs may omit downloadDependencies for framework references.
        // Fall back to explicit frameworkReferences in the assets file.
        if (frameworkNode.TryGetProperty("frameworkReferences", out var frameworkReferences) &&
            frameworkReferences.ValueKind == JsonValueKind.Object)
        {
            foreach (var frameworkRef in frameworkReferences.EnumerateObject())
            {
                var sharedFrameworkName = frameworkRef.Name;
                if (string.Equals(sharedFrameworkName, "Microsoft.NETCore.App", StringComparison.OrdinalIgnoreCase))
                    continue;

                var packId = $"{sharedFrameworkName}.Ref";
                if (requestedPackIds.Any(x => string.Equals(x.PackId, packId, StringComparison.OrdinalIgnoreCase)))
                    continue;

                requestedPackIds.Add((packId, sharedFrameworkName, Version: null));
            }
        }

        if (requestedPackIds.Count == 0)
            return ImmutableArray<string>.Empty;

        var roots = dotnetRoots.Distinct(StringComparer.Ordinal).ToArray();
        var requestedFrameworkVersion = TargetFrameworkMoniker.TryParse(targetFramework, out var tfmMoniker) && tfmMoniker is not null
            ? $"{tfmMoniker.Version.Major}.{tfmMoniker.Version.Minor}.0"
            : string.Empty;

        foreach (var (packId, sharedFrameworkName, version) in requestedPackIds)
        {
            var versionToUse = string.IsNullOrWhiteSpace(version) ? requestedFrameworkVersion : version;
            foreach (var dotnetRoot in roots)
            {
                if (!string.IsNullOrWhiteSpace(versionToUse))
                {
                    var runtimeRefs = ResolveSharedFrameworkRuntimeAssemblies(dotnetRoot, sharedFrameworkName, versionToUse);
                    if (!runtimeRefs.IsDefaultOrEmpty)
                    {
                        resolved.AddRange(runtimeRefs);
                        break;
                    }
                }

                var packRoot = Path.Combine(dotnetRoot, "packs", packId);
                if (!Directory.Exists(packRoot))
                    continue;

                var selectedVersion = SelectInstalledPackVersion(packRoot, versionToUse);
                if (string.IsNullOrWhiteSpace(selectedVersion))
                    continue;

                var packRefDir = Path.Combine(packRoot, selectedVersion, "ref");
                if (!Directory.Exists(packRefDir))
                    continue;

                var tfmDir = Path.Combine(packRefDir, targetFramework);
                if (!Directory.Exists(tfmDir))
                {
                    tfmDir = Directory.EnumerateDirectories(packRefDir)
                        .FirstOrDefault(path => string.Equals(Path.GetFileName(path), targetFramework, StringComparison.OrdinalIgnoreCase))
                        ?? string.Empty;
                }

                if (!Directory.Exists(tfmDir))
                    continue;

                resolved.AddRange(Directory.EnumerateFiles(tfmDir, "*.dll", SearchOption.TopDirectoryOnly));
                break;
            }
        }

        return resolved
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();
    }

    private static ImmutableArray<string> ResolveSharedFrameworkRuntimeAssemblies(
        string dotnetRoot,
        string sharedFrameworkName,
        string requestedVersion)
    {
        var sharedRoot = Path.Combine(dotnetRoot, "shared", sharedFrameworkName);
        if (!Directory.Exists(sharedRoot))
            return ImmutableArray<string>.Empty;

        var selectedVersion = SelectInstalledPackVersion(sharedRoot, requestedVersion);
        if (string.IsNullOrWhiteSpace(selectedVersion))
            return ImmutableArray<string>.Empty;

        var runtimeDir = Path.Combine(sharedRoot, selectedVersion);
        if (!Directory.Exists(runtimeDir))
            return ImmutableArray<string>.Empty;

        return Directory.EnumerateFiles(runtimeDir, "*.dll", SearchOption.TopDirectoryOnly)
            .ToImmutableArray();
    }

    private static string SelectInstalledPackVersion(string packRoot, string requestedVersion)
    {
        if (requestedVersion.Length > 0 && Directory.Exists(Path.Combine(packRoot, requestedVersion)))
            return requestedVersion;

        var requested = ParseVersionLoose(requestedVersion);
        Version? latest = null;
        Version? compatible = null;
        var latestName = string.Empty;
        var compatibleName = string.Empty;
        foreach (var directory in Directory.EnumerateDirectories(packRoot))
        {
            var name = Path.GetFileName(directory);
            if (ParseVersionLoose(name) is not { } version)
                continue;

            if (version > latest)
            {
                latest = version;
                latestName = name;
            }

            if (requested is not null && version.Major == requested.Major &&
                version.Minor == requested.Minor && version > compatible)
            {
                compatible = version;
                compatibleName = name;
            }
        }

        return compatible is null ? latestName : compatibleName;
    }

    private static Version? ParseVersionLoose(string value)
    {
        var separator = value.IndexOf('-');
        var core = separator < 0 ? value.AsSpan() : value.AsSpan(0, separator);
        return Version.TryParse(core, out var parsed) ? parsed : null;
    }

    internal static string NormalizeVersionRange(string versionRange)
    {
        var trimmed = versionRange.Trim();
        if (trimmed.Length == 0)
            return string.Empty;
        if (!trimmed.StartsWith("[", StringComparison.Ordinal) && !trimmed.StartsWith("(", StringComparison.Ordinal))
            return trimmed;

        var body = trimmed.Trim('[', ']', '(', ')');
        var first = body.Split(',', StringSplitOptions.RemoveEmptyEntries | StringSplitOptions.TrimEntries).FirstOrDefault();
        return first ?? string.Empty;
    }
}
