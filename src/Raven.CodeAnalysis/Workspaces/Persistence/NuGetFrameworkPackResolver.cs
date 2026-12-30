using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Xml.Linq;

namespace Raven.CodeAnalysis;

internal static class NuGetFrameworkPackResolver
{
    internal static ImmutableArray<string> Resolve(
        JsonElement root, string targetFramework, IEnumerable<string> dotnetRoots, string? globalPackagesFolder = null)
    {
        if (!root.TryGetProperty("project", out var projectElement) || projectElement.ValueKind != JsonValueKind.Object)
            return ImmutableArray<string>.Empty;
        if (!projectElement.TryGetProperty("frameworks", out var frameworksElement) || frameworksElement.ValueKind != JsonValueKind.Object)
            return ImmutableArray<string>.Empty;

        var frameworkNode = NuGetPackageResolver.FindTarget(frameworksElement, targetFramework);
        if (frameworkNode.ValueKind != JsonValueKind.Object)
            return ImmutableArray<string>.Empty;

        var requestedPackIds = new List<(string PackId, string SharedFrameworkName, string? Version)>();
        var resolved = ImmutableArray.CreateBuilder<string>();

        const string desktop = "Microsoft.WindowsDesktop.App";
        const string core = "Microsoft.NETCore.App";
        var hasReferences = frameworkNode.TryGetProperty("frameworkReferences", out var references) &&
            references.ValueKind == JsonValueKind.Object;
        var windows = hasReferences && TargetFrameworkMoniker.TryParse(targetFramework, out var moniker) &&
            string.Equals(moniker?.TargetPlatform, "windows", StringComparison.OrdinalIgnoreCase) &&
            (references.TryGetProperty(desktop, out _) || references.TryGetProperty(desktop + ".WindowsForms", out _) ||
                references.TryGetProperty(desktop + ".WPF", out _));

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
                if (!windows && string.Equals(sharedFrameworkName, core, StringComparison.OrdinalIgnoreCase))
                    continue;

                // SDK downloads can include packs the project never referenced.
                if (windows && sharedFrameworkName != desktop && !references.TryGetProperty(sharedFrameworkName, out _))
                    continue;

                requestedPackIds.Add((name, sharedFrameworkName, version));
            }
        }

        // Newer SDKs may omit downloadDependencies for framework references.
        // Fall back to explicit frameworkReferences in the assets file.
        if (hasReferences)
        {
            foreach (var frameworkRef in references.EnumerateObject())
            {
                var sharedFrameworkName = frameworkRef.Name;
                if (!windows && string.Equals(sharedFrameworkName, core, StringComparison.OrdinalIgnoreCase))
                    continue;

                if (windows && sharedFrameworkName is "Microsoft.WindowsDesktop.App.WindowsForms" or "Microsoft.WindowsDesktop.App.WPF")
                    sharedFrameworkName = desktop;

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
            if (windows && sharedFrameworkName is core or desktop)
            {
                var baseTfm = targetFramework.Split('-')[0];
                var directory = FindTargetingPack(roots, globalPackagesFolder, packId, version, baseTfm, requestedFrameworkVersion);
                if (directory is not null)
                    resolved.AddRange(ReadTargetingPack(directory, baseTfm, references));

                continue;
            }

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

    private static string? FindTargetingPack(string[] roots, string? packages, string pack, string? version,
        string baseTfm, string frameworkVersion)
    {
        if (version is not null && (Path.GetFileName(version) != version || version is "." or ".."))
            return null;

        if (version is not null && packages is not null)
        {
            var downloaded = Path.Combine(packages, pack.ToLowerInvariant(), version.ToLowerInvariant());
            if (Directory.Exists(Path.Combine(downloaded, "ref", baseTfm)))
                return downloaded;
        }

        foreach (var root in roots)
        {
            var packRoot = Path.Combine(root, "packs", pack);
            if (!Directory.Exists(packRoot))
                continue;

            var candidate = Path.Combine(packRoot, version ?? SelectInstalledPackVersion(packRoot, frameworkVersion));
            if (Directory.Exists(Path.Combine(candidate, "ref", baseTfm)))
                return candidate;
        }

        return null;
    }

    // Windows Forms and WPF share one pack. Only expose the selected profiles.
    private static ImmutableArray<string> ReadTargetingPack(string directory, string baseTfm, JsonElement references)
    {
        var manifest = Path.Combine(directory, "data", "FrameworkList.xml");
        if (!File.Exists(manifest))
            return ImmutableArray<string>.Empty;

        var result = ImmutableArray.CreateBuilder<string>();
        var refDir = Path.Combine(directory, "ref", baseTfm);
        var all = references.TryGetProperty("Microsoft.WindowsDesktop.App", out _);
        foreach (var file in XDocument.Load(manifest).Descendants("File"))
        {
            if (file.Attribute("Type")?.Value != "Managed" || file.Attribute("Path")?.Value is not { } relative)
                continue;

            if (!all && file.Attribute("Profile")?.Value is { } profiles &&
                !profiles.Split(';').Any(profile => references.TryGetProperty("Microsoft.WindowsDesktop.App." + profile, out _)))
                continue;

            var path = Path.Combine(refDir, Path.GetFileName(relative));
            if (File.Exists(path))
                result.Add(path);
        }

        return result.ToImmutable();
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
