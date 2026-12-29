using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Text.Json;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

internal static partial class NuGetPackageResolver
{
    internal static PackageResolutionResult ResolveReferencesFromAssets(
        string assetsPath,
        string globalPackagesFolder,
        string targetFramework)
    {
        var resolution = ParseResolutionFromAssets(
            assetsPath,
            globalPackagesFolder,
            targetFramework);
        return CreatePackageResolution(
            resolution.PackageReferencePaths.Concat(resolution.FrameworkPackReferencePaths),
            resolution.MacroReferencePaths,
            resolution.MacroDependencyPaths,
            resolution.AnalyzerReferencePaths);
    }

    private static PackageResolutionResult CreatePackageResolution(
        IEnumerable<string> resolvedPaths,
        IEnumerable<string> resolvedMacroPaths,
        IEnumerable<string> resolvedMacroDependencyPaths,
        IEnumerable<string> resolvedAnalyzerPaths)
    {
        var metadataReferences = resolvedPaths
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Select(static path => (MetadataReference)MetadataReference.CreateFromFile(path))
            .ToImmutableArray();
        var macroDependencyPaths = resolvedMacroDependencyPaths
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();
        var macroReferences = resolvedMacroPaths
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Select(path => MacroReference.CreateFromFile(
                path,
                sourceProjectFilePath: null,
                dependencyAssemblyPaths: macroDependencyPaths))
            .ToImmutableArray();

        var analyzerReferencePaths = resolvedAnalyzerPaths
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .ToImmutableArray();

        return new PackageResolutionResult(metadataReferences, macroReferences, analyzerReferencePaths);
    }

    private static RestoreResolutionResult ParseResolutionFromAssets(string assetsPath, string globalPackagesFolder, string targetFramework)
    {
        using var stream = File.OpenRead(assetsPath);
        using var document = JsonDocument.Parse(stream);
        var root = document.RootElement;

        if (!root.TryGetProperty("targets", out var targets) || targets.ValueKind != JsonValueKind.Object)
            throw new InvalidDataException($"'{assetsPath}' is missing targets.");
        if (!root.TryGetProperty("libraries", out var libraries) || libraries.ValueKind != JsonValueKind.Object)
            throw new InvalidDataException($"'{assetsPath}' is missing libraries.");

        var target = FindTarget(targets, targetFramework);
        if (target.ValueKind != JsonValueKind.Object)
            throw new InvalidDataException($"Could not find target '{targetFramework}' in '{assetsPath}'.");

        var directPackageIds = GetDirectPackageIds(root, targetFramework);
        var resolvedPackagePaths = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroPaths = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroDependencyPaths = ImmutableArray.CreateBuilder<string>();
        var resolvedAnalyzerPaths = ImmutableArray.CreateBuilder<string>();
        foreach (var libraryTarget in target.EnumerateObject())
        {
            var libraryName = libraryTarget.Name;
            var libraryPayload = libraryTarget.Value;
            if (!libraries.TryGetProperty(libraryName, out var libraryInfo))
                continue;
            if (!libraryInfo.TryGetProperty("path", out var libraryPathElement))
                continue;

            var packagePath = libraryPathElement.GetString();
            if (string.IsNullOrWhiteSpace(packagePath))
                continue;

            var packageRoot = Path.Combine(globalPackagesFolder, packagePath.Replace('/', Path.DirectorySeparatorChar));
            var separator = libraryName.IndexOf('/');
            var packageId = separator < 0 ? libraryName : libraryName[..separator];
            if (directPackageIds.Contains(packageId) &&
                libraryInfo.TryGetProperty("files", out var packageFiles) &&
                packageFiles.ValueKind == JsonValueKind.Array)
            {
                foreach (var packageFile in packageFiles.EnumerateArray())
                {
                    var assetPath = packageFile.GetString();
                    if (string.IsNullOrWhiteSpace(assetPath) ||
                        !assetPath.StartsWith("analyzers/dotnet/", StringComparison.OrdinalIgnoreCase) ||
                        !assetPath.EndsWith(".dll", StringComparison.OrdinalIgnoreCase))
                    {
                        continue;
                    }

                    var fullPath = Path.Combine(
                        packageRoot,
                        assetPath.Replace('/', Path.DirectorySeparatorChar));
                    if (File.Exists(fullPath))
                        resolvedAnalyzerPaths.Add(fullPath);
                }
            }

            if (libraryPayload.TryGetProperty("compile", out var compileAssets) &&
                compileAssets.ValueKind == JsonValueKind.Object)
            {
                foreach (var compileAsset in compileAssets.EnumerateObject())
                {
                    if (!compileAsset.Name.EndsWith(".dll", StringComparison.OrdinalIgnoreCase))
                        continue;
                    var fullPath = Path.Combine(
                        packageRoot,
                        compileAsset.Name.Replace('/', Path.DirectorySeparatorChar));
                    if (File.Exists(fullPath))
                        resolvedPackagePaths.Add(fullPath);
                }
            }

            if (libraryPayload.TryGetProperty("runtime", out var runtimeAssets) &&
                runtimeAssets.ValueKind == JsonValueKind.Object)
            {
                foreach (var runtimeAsset in runtimeAssets.EnumerateObject())
                {
                    if (!runtimeAsset.Name.EndsWith(".dll", StringComparison.OrdinalIgnoreCase))
                        continue;

                    var fullPath = Path.Combine(
                        packageRoot,
                        runtimeAsset.Name.Replace('/', Path.DirectorySeparatorChar));
                    if (!File.Exists(fullPath))
                        continue;

                    resolvedMacroDependencyPaths.Add(fullPath);
                    if (MacroAssemblyMetadata.HasCompilerPluginMarker(fullPath))
                        resolvedMacroPaths.Add(fullPath);
                }
            }
        }

        var resolvedFrameworkPackPaths = NuGetFrameworkPackResolver.Resolve(root, targetFramework, ReferenceAssemblyPaths.GetDotNetRoots());

        return new RestoreResolutionResult(
            resolvedPackagePaths.ToImmutable(),
            resolvedMacroPaths.ToImmutable(),
            resolvedMacroDependencyPaths.ToImmutable(),
            resolvedAnalyzerPaths.ToImmutable(),
            resolvedFrameworkPackPaths);
    }

    private static ImmutableHashSet<string> GetDirectPackageIds(JsonElement root, string targetFramework)
    {
        if (!root.TryGetProperty("project", out var projectElement) ||
            projectElement.ValueKind != JsonValueKind.Object ||
            !projectElement.TryGetProperty("frameworks", out var frameworksElement) ||
            frameworksElement.ValueKind != JsonValueKind.Object)
        {
            return ImmutableHashSet<string>.Empty.WithComparer(StringComparer.OrdinalIgnoreCase);
        }

        var frameworkNode = FindTarget(frameworksElement, targetFramework);
        if (frameworkNode.ValueKind != JsonValueKind.Object ||
            !frameworkNode.TryGetProperty("dependencies", out var dependencies) ||
            dependencies.ValueKind != JsonValueKind.Object)
        {
            return ImmutableHashSet<string>.Empty.WithComparer(StringComparer.OrdinalIgnoreCase);
        }

        return dependencies.EnumerateObject()
            .Select(static dependency => dependency.Name)
            .ToImmutableHashSet(StringComparer.OrdinalIgnoreCase);
    }

    internal static JsonElement FindTarget(JsonElement targets, string targetFramework)
    {
        if (targets.TryGetProperty(targetFramework, out var exact))
            return exact;

        var canonical = TargetFrameworkMoniker.TryParse(targetFramework, out var parsed)
            ? parsed!.ToFrameworkString()
            : null;
        var prefix = targetFramework + "/";
        var canonicalPrefix = canonical is null ? null : canonical + "/";
        JsonElement fallback = default;
        foreach (var target in targets.EnumerateObject())
        {
            var name = target.Name;
            if (string.Equals(name, targetFramework, StringComparison.OrdinalIgnoreCase) ||
                string.Equals(name, canonical, StringComparison.OrdinalIgnoreCase))
                return target.Value;

            if (fallback.ValueKind == JsonValueKind.Undefined &&
                (name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase) ||
                 canonicalPrefix is not null && name.StartsWith(canonicalPrefix, StringComparison.OrdinalIgnoreCase)))
                fallback = target.Value;
        }

        return fallback;
    }

    private sealed record RestoreResolutionResult(
        ImmutableArray<string> PackageReferencePaths,
        ImmutableArray<string> MacroReferencePaths,
        ImmutableArray<string> MacroDependencyPaths,
        ImmutableArray<string> AnalyzerReferencePaths,
        ImmutableArray<string> FrameworkPackReferencePaths)
    {
        public static RestoreResolutionResult Empty { get; } = new(
            ImmutableArray<string>.Empty,
            ImmutableArray<string>.Empty,
            ImmutableArray<string>.Empty,
            ImmutableArray<string>.Empty,
            ImmutableArray<string>.Empty);
    }

    internal sealed record PackageResolutionResult(
        ImmutableArray<MetadataReference> MetadataReferences,
        ImmutableArray<MacroReference> MacroReferences,
        ImmutableArray<string> AnalyzerReferencePaths)
    {
        public static PackageResolutionResult Empty { get; } = new(
            ImmutableArray<MetadataReference>.Empty,
            ImmutableArray<MacroReference>.Empty,
            ImmutableArray<string>.Empty);
    }
}
