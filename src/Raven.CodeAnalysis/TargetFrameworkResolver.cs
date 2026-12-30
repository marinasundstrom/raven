using System.Text.RegularExpressions;

namespace Raven.CodeAnalysis;

public static class TargetFrameworkResolver
{
    public static TargetFrameworkVersion ResolveVersion(string? tfmOrFull = null)
    {
        if (string.IsNullOrWhiteSpace(tfmOrFull))
        {
            return ResolveLatestInstalledVersion();
        }

        var parsed = TargetFrameworkMoniker.Parse(tfmOrFull);
        EnsureInstalled(parsed);
        return new TargetFrameworkVersion(parsed);
    }

    public static TargetFrameworkVersion ResolveLatestInstalledVersion(string? sdkVersion = null, string? targetFramework = null, string packId = "Microsoft.NETCore.App.Ref")
    {
        var versions = GetInstalledVersions(sdkVersion, targetFramework, packId);
        var latest = versions
            .OrderByDescending(v => v.Moniker.Version)
            .ThenByDescending(v => v.Moniker.ToTfm(), StringComparer.OrdinalIgnoreCase)
            .FirstOrDefault();

        return latest ?? new TargetFrameworkVersion(new TargetFrameworkMoniker(FrameworkId.NetCoreApp, new Version(9, 0)));
    }

    public static TargetFrameworkVersion[] GetInstalledVersions(string? sdkVersion = null, string? targetFramework = null, string packId = "Microsoft.NETCore.App.Ref")
    {
        var list = new List<TargetFrameworkVersion>();

        var sdkFilter = CreateFilter(sdkVersion);
        var frameworkFilter = CreateFilter(targetFramework);
        foreach (var root in ReferenceAssemblyPaths.GetDotNetRoots().Distinct(StringComparer.Ordinal))
        {
            var packRoot = Path.Combine(root, "packs", packId);
            if (!Directory.Exists(packRoot))
                continue;

            foreach (var versionDir in Directory.EnumerateDirectories(packRoot))
            {
                var versionName = Path.GetFileName(versionDir)!;
                if (sdkFilter is not null && !sdkFilter.IsMatch(versionName))
                    continue;

                var refRoot = Path.Combine(versionDir, "ref");
                if (!Directory.Exists(refRoot))
                    continue;

                foreach (var tfmDir in Directory.EnumerateDirectories(refRoot))
                {
                    var tfmName = Path.GetFileName(tfmDir)!;
                    if (frameworkFilter is not null && !frameworkFilter.IsMatch(tfmName))
                        continue;

                    if (TargetFrameworkMoniker.TryParse(tfmName, out var tfm))
                        list.Add(new TargetFrameworkVersion(tfm!));
                }
            }
        }

        return list.ToArray();
    }

    private static Regex? CreateFilter(string? pattern)
        => string.IsNullOrWhiteSpace(pattern) || pattern == "*"
            ? null
            : new Regex(ReferenceAssemblyPaths.WildcardToRegex(pattern), RegexOptions.IgnoreCase);

    public static void EnsureInstalled(TargetFrameworkMoniker tfm)
    {
        var name = tfm.ToTfm();
        if (ReferenceAssemblyPaths.GetReferenceAssemblyDir(targetFramework: name) is null)
            throw new InvalidOperationException($"The target framework '{name}' is not installed.");

        // TODO: probe platform targeting packs and workloads when needed.
    }

    public static string[] GetReferenceAssemblies(TargetFrameworkVersion version, string? sdkVersion = null, string packId = "Microsoft.NETCore.App.Ref")
    {
        EnsureInstalled(version.Moniker);
        return ReferenceAssemblyPaths.GetReferenceAssemblyPaths(sdkVersion, version.Moniker.ToTfm(), packId);
    }

    public static string? GetDirectoryPath(TargetFrameworkVersion version, string? sdkVersion = null, string packId = "Microsoft.NETCore.App.Ref")
    {
        EnsureInstalled(version.Moniker);
        return ReferenceAssemblyPaths.GetReferenceAssemblyDir(sdkVersion, version.Moniker.ToTfm(), packId);
    }

    public static string GetRuntimeDll(TargetFrameworkVersion version, string? sdkVersion = null, string packId = "Microsoft.NETCore.App.Ref")
    {
        var dir = GetDirectoryPath(version, sdkVersion, packId);
        return Path.Combine(dir!, "System.Runtime.dll");
    }
}
