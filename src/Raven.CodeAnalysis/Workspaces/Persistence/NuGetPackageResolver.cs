using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text;
using System.Xml.Linq;

using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis;

internal static partial class NuGetPackageResolver
{
    private static readonly ImmutableHashSet<string> s_platformAssemblyNames =
        GetPlatformAssemblyNames();

    public static PackageResolutionResult ResolveReferences(
        string projectFilePath,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences,
        bool allowRestore = true)
    {
        if (packageReferences.IsDefaultOrEmpty && frameworkReferences.IsDefaultOrEmpty)
            return PackageResolutionResult.Empty;

        var globalPackagesFolder = GetGlobalPackagesFolder();
        var resolvedPaths = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroPaths = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroDependencyPaths = ImmutableArray.CreateBuilder<string>();
        var resolvedAnalyzerPaths = ImmutableArray.CreateBuilder<string>();

        if (TryResolveFromExistingAssets(
                projectFilePath,
                globalPackagesFolder,
                targetFramework,
                out var existingAssetsResolution))
        {
            resolvedPaths.AddRange(existingAssetsResolution.PackageReferencePaths);
            resolvedPaths.AddRange(existingAssetsResolution.FrameworkPackReferencePaths);
            resolvedMacroPaths.AddRange(existingAssetsResolution.MacroReferencePaths);
            resolvedMacroDependencyPaths.AddRange(existingAssetsResolution.MacroDependencyPaths);
            resolvedAnalyzerPaths.AddRange(existingAssetsResolution.AnalyzerReferencePaths);
        }
        else if (frameworkReferences.IsDefaultOrEmpty &&
            TryResolveDirectlyFromGlobalCache(globalPackagesFolder, targetFramework, packageReferences, out var directReferences))
        {
            resolvedPaths.AddRange(directReferences.PackageReferencePaths);
            resolvedMacroPaths.AddRange(directReferences.MacroReferencePaths);
            resolvedMacroDependencyPaths.AddRange(directReferences.MacroDependencyPaths);
            resolvedAnalyzerPaths.AddRange(directReferences.AnalyzerReferencePaths);
        }
        else if (allowRestore)
        {
            var restoreResult = RestoreAndResolveReferencesFromAssets(
                projectFilePath,
                globalPackagesFolder,
                targetFramework,
                packageReferences,
                frameworkReferences);

            resolvedPaths.AddRange(restoreResult.PackageReferencePaths);
            resolvedPaths.AddRange(restoreResult.FrameworkPackReferencePaths);
            resolvedMacroPaths.AddRange(restoreResult.MacroReferencePaths);
            resolvedMacroDependencyPaths.AddRange(restoreResult.MacroDependencyPaths);
            resolvedAnalyzerPaths.AddRange(restoreResult.AnalyzerReferencePaths);
        }

        return CreatePackageResolution(
            resolvedPaths,
            resolvedMacroPaths,
            resolvedMacroDependencyPaths,
            resolvedAnalyzerPaths);
    }

    private static bool TryResolveFromExistingAssets(
        string projectFilePath,
        string globalPackagesFolder,
        string targetFramework,
        out RestoreResolutionResult resolution)
    {
        var projectDirectory = Path.GetDirectoryName(projectFilePath) ?? Environment.CurrentDirectory;
        var assetsPath = Path.Combine(projectDirectory, "obj", "project.assets.json");
        if (!File.Exists(assetsPath))
        {
            resolution = RestoreResolutionResult.Empty;
            return false;
        }

        if (File.GetLastWriteTimeUtc(assetsPath) < File.GetLastWriteTimeUtc(projectFilePath))
        {
            resolution = RestoreResolutionResult.Empty;
            return false;
        }

        resolution = ParseResolutionFromAssets(assetsPath, globalPackagesFolder, targetFramework);
        return true;
    }

    private static bool TryResolveDirectlyFromGlobalCache(
        string globalPackagesFolder,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        out RestoreResolutionResult references)
    {
        var resolved = ImmutableArray.CreateBuilder<string>();
        var resolvedMacros = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroDependencies = ImmutableArray.CreateBuilder<string>();
        var resolvedAnalyzers = ImmutableArray.CreateBuilder<string>();

        foreach (var package in packageReferences)
        {
            var packageVersion = NuGetFrameworkPackResolver.NormalizeVersionRange(package.Version);
            var packageRoot = Path.Combine(
                globalPackagesFolder,
                package.Id.ToLowerInvariant(),
                packageVersion.ToLowerInvariant());

            if (HasPackageDependencies(packageRoot))
            {
                references = RestoreResolutionResult.Empty;
                return false;
            }

            var packageReferencesForTarget = ResolvePackageAssemblies(packageRoot, targetFramework);
            var analyzerAssemblies = ResolveAnalyzerAssemblies(packageRoot);
            if (packageReferencesForTarget.IsDefaultOrEmpty && analyzerAssemblies.IsDefaultOrEmpty)
            {
                references = RestoreResolutionResult.Empty;
                return false;
            }

            resolved.AddRange(packageReferencesForTarget);
            var implementationAssemblies = ResolveAssembliesFromGroupFolder(
                packageRoot,
                "lib",
                targetFramework);
            resolvedMacros.AddRange(
                implementationAssemblies.Where(
                    MacroAssemblyMetadata.HasCompilerPluginMarker));
            resolvedMacroDependencies.AddRange(implementationAssemblies);
            resolvedAnalyzers.AddRange(analyzerAssemblies);
        }

        if (!CanResolveMacroDependenciesDirectly(
                resolvedMacros,
                resolvedMacroDependencies))
        {
            references = RestoreResolutionResult.Empty;
            return false;
        }

        references = new RestoreResolutionResult(
            resolved.Distinct(StringComparer.OrdinalIgnoreCase).ToImmutableArray(),
            resolvedMacros.Distinct(StringComparer.OrdinalIgnoreCase).ToImmutableArray(),
            resolvedMacroDependencies.Distinct(StringComparer.OrdinalIgnoreCase).ToImmutableArray(),
            resolvedAnalyzers.Distinct(StringComparer.OrdinalIgnoreCase).ToImmutableArray(),
            ImmutableArray<string>.Empty);

        return true;
    }

    private static bool HasPackageDependencies(string packageRoot)
    {
        var nuspecPath = Directory.Exists(packageRoot)
            ? Directory.EnumerateFiles(packageRoot, "*.nuspec", SearchOption.TopDirectoryOnly).FirstOrDefault()
            : null;
        if (nuspecPath is null)
            return false;

        try
        {
            return XDocument.Load(nuspecPath)
                .Descendants()
                .Any(static element => string.Equals(element.Name.LocalName, "dependency", StringComparison.OrdinalIgnoreCase));
        }
        catch
        {
            // An unreadable package manifest cannot prove that resolving only the
            // direct package assembly is complete. Fall back to NuGet restore.
            return true;
        }
    }

    private static bool CanResolveMacroDependenciesDirectly(
        IEnumerable<string> macroAssemblyPaths,
        IEnumerable<string> dependencyAssemblyPaths)
    {
        var availableAssemblyPaths = dependencyAssemblyPaths
            .Select(path => (
                Name: MacroAssemblyMetadata.GetAssemblyName(path),
                Path: path))
            .Where(static item => !string.IsNullOrWhiteSpace(item.Name))
            .GroupBy(static item => item.Name!, StringComparer.OrdinalIgnoreCase)
            .ToDictionary(
                static group => group.Key,
                static group => group.First().Path,
                StringComparer.OrdinalIgnoreCase);
        var pending = new Queue<string>(macroAssemblyPaths);
        var visited = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

        while (pending.TryDequeue(out var assemblyPath))
        {
            if (!visited.Add(assemblyPath))
                continue;

            foreach (var referencedAssemblyName in
                     MacroAssemblyMetadata.GetReferencedAssemblyNames(assemblyPath))
            {
                if (IsSharedMacroDependency(referencedAssemblyName))
                    continue;
                if (!availableAssemblyPaths.TryGetValue(
                        referencedAssemblyName,
                        out var dependencyPath))
                    return false;

                pending.Enqueue(dependencyPath);
            }
        }

        return true;
    }

    private static bool IsSharedMacroDependency(string assemblyName)
        => string.Equals(
                assemblyName,
                typeof(IMacroDefinition).Assembly.GetName().Name,
                StringComparison.OrdinalIgnoreCase)
            || s_platformAssemblyNames.Contains(assemblyName);

    private static ImmutableHashSet<string> GetPlatformAssemblyNames()
    {
        if (AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES") is not string paths)
        {
            return ImmutableHashSet.Create<string>(
                StringComparer.OrdinalIgnoreCase);
        }

        return paths
            .Split(Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries)
            .Select(Path.GetFileNameWithoutExtension)
            .OfType<string>()
            .Where(static name => !string.IsNullOrWhiteSpace(name))
            .ToImmutableHashSet(StringComparer.OrdinalIgnoreCase);
    }

    private static RestoreResolutionResult RestoreAndResolveReferencesFromAssets(
        string projectFilePath,
        string globalPackagesFolder,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences)
    {
        var projectDirectory = Path.GetDirectoryName(projectFilePath)
            ?? throw new InvalidOperationException($"Unable to determine project directory for '{projectFilePath}'.");
        var scratchDir = Path.Combine(projectDirectory, ".raven", "nuget-restore", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(scratchDir);

        var tempProjectPath = Path.Combine(scratchDir, "Restore.csproj");
        var tempProjectXml = BuildTemporaryRestoreProject(targetFramework, packageReferences, frameworkReferences);
        File.WriteAllText(tempProjectPath, tempProjectXml);

        try
        {
            Restore(tempProjectPath, projectDirectory, globalPackagesFolder);

            var assetsPath = Path.Combine(scratchDir, "obj", "project.assets.json");
            if (!File.Exists(assetsPath))
                throw new InvalidOperationException($"Restore succeeded but '{assetsPath}' was not generated.");

            return ParseResolutionFromAssets(assetsPath, globalPackagesFolder, targetFramework);
        }
        finally
        {
            try
            {
                Directory.Delete(scratchDir, recursive: true);
            }
            catch
            {
                // Best effort cleanup.
            }
        }
    }

    private static string BuildTemporaryRestoreProject(
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences)
    {
        var sb = new StringBuilder();
        sb.AppendLine("<Project Sdk=\"Microsoft.NET.Sdk\">");
        sb.AppendLine("  <PropertyGroup>");
        sb.AppendLine($"    <TargetFramework>{targetFramework}</TargetFramework>");
        sb.AppendLine("  </PropertyGroup>");
        sb.AppendLine("  <ItemGroup>");
        foreach (var package in packageReferences)
            sb.AppendLine($"    <PackageReference Include=\"{package.Id}\" Version=\"{package.Version}\" />");
        foreach (var framework in frameworkReferences)
            sb.AppendLine($"    <FrameworkReference Include=\"{framework.Name}\" />");
        sb.AppendLine("  </ItemGroup>");
        sb.AppendLine("</Project>");
        return sb.ToString();
    }

    private static void Restore(string tempProjectPath, string workingDirectory, string globalPackagesFolder)
    {
        var startInfo = new ProcessStartInfo
        {
            FileName = "dotnet",
            WorkingDirectory = workingDirectory,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            UseShellExecute = false
        };

        startInfo.ArgumentList.Add("restore");
        startInfo.ArgumentList.Add(tempProjectPath);
        startInfo.ArgumentList.Add("--verbosity");
        startInfo.ArgumentList.Add("quiet");
        startInfo.Environment["NUGET_PACKAGES"] = globalPackagesFolder;
        ClearInheritedMsBuildEnvironment(startInfo);

        using var process = Process.Start(startInfo)
            ?? throw new InvalidOperationException("Unable to start 'dotnet restore'.");
        var stdout = process.StandardOutput.ReadToEnd();
        var stderr = process.StandardError.ReadToEnd();
        process.WaitForExit();

        if (process.ExitCode != 0)
        {
            var output = string.Join(
                Environment.NewLine,
                new[] { stdout, stderr }.Where(static text => !string.IsNullOrWhiteSpace(text)));
            throw new InvalidOperationException($"NuGet restore failed for '{tempProjectPath}'.{Environment.NewLine}{output}");
        }
    }

    internal static void ClearInheritedMsBuildEnvironment(ProcessStartInfo startInfo)
    {
        // In-process MSBuild registration and SDK builds may pin MSBuild paths
        // in the parent environment. A nested dotnet restore must resolve all
        // MSBuild components from the SDK selected by normal dotnet discovery.
        startInfo.Environment.Remove("MSBUILD_EXE_PATH");
        startInfo.Environment.Remove("MSBuildExtensionsPath");
        startInfo.Environment.Remove("MSBuildExtensionsPath32");
        startInfo.Environment.Remove("MSBuildExtensionsPath64");
        startInfo.Environment.Remove("MSBuildSDKsPath");
        startInfo.Environment.Remove("DOTNET_MSBUILD_SDK_RESOLVER_CLI_DIR");
        startInfo.Environment.Remove("DOTNET_MSBUILD_SDK_RESOLVER_SDKS_DIR");
        startInfo.Environment.Remove("DOTNET_MSBUILD_SDK_RESOLVER_SDKS_VER");
    }

    private static ImmutableArray<string> ResolvePackageAssemblies(string packageRoot, string targetFramework)
    {
        if (!Directory.Exists(packageRoot))
            return ImmutableArray<string>.Empty;

        var fromRef = ResolveAssembliesFromGroupFolder(packageRoot, "ref", targetFramework);
        if (!fromRef.IsDefaultOrEmpty)
            return fromRef;

        return ResolveAssembliesFromGroupFolder(packageRoot, "lib", targetFramework);
    }

    private static ImmutableArray<string> ResolveAnalyzerAssemblies(string packageRoot)
    {
        var analyzerRoot = Path.Combine(packageRoot, "analyzers", "dotnet");
        if (!Directory.Exists(analyzerRoot))
            return ImmutableArray<string>.Empty;

        return Directory.EnumerateFiles(analyzerRoot, "*.dll", SearchOption.AllDirectories)
            .ToImmutableArray();
    }

    private static ImmutableArray<string> ResolveAssembliesFromGroupFolder(string packageRoot, string groupFolder, string targetFramework)
    {
        var root = Path.Combine(packageRoot, groupFolder);
        if (!Directory.Exists(root))
            return ImmutableArray<string>.Empty;

        var targetDirectory = Path.Combine(root, targetFramework);
        if (!Directory.Exists(targetDirectory))
            return ImmutableArray<string>.Empty;

        return Directory.EnumerateFiles(targetDirectory, "*.dll", SearchOption.TopDirectoryOnly)
            .ToImmutableArray();
    }

    private static string GetGlobalPackagesFolder()
    {
        var env = Environment.GetEnvironmentVariable("NUGET_PACKAGES");
        if (!string.IsNullOrWhiteSpace(env))
            return Path.GetFullPath(env);

        var home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile);
        if (string.IsNullOrWhiteSpace(home))
            throw new InvalidOperationException("Unable to determine user profile for the NuGet global package cache.");
        return Path.Combine(home, ".nuget", "packages");
    }
}
