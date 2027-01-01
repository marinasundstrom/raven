using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Xml;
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
        bool allowRestore = true,
        bool enableWindowsTargeting = false)
    {
        if (packageReferences.IsDefaultOrEmpty && frameworkReferences.IsDefaultOrEmpty)
            return PackageResolutionResult.Empty;

        return ResolveInFolder(projectFilePath, GetGlobalPackagesFolder(), targetFramework, packageReferences, frameworkReferences, allowRestore, enableWindowsTargeting);
    }

    internal static PackageResolutionResult ResolveInFolder(
        string projectFilePath,
        string globalPackagesFolder,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences,
        bool allowRestore,
        bool enableWindowsTargeting = false)
    {
        var projectDirectory = Path.GetDirectoryName(projectFilePath) ?? Environment.CurrentDirectory;
        var assetsPath = Path.Combine(projectDirectory, "obj", "project.assets.json");
        if (!TomlProjectReader.IsToml(projectFilePath) && File.Exists(assetsPath) && File.GetLastWriteTimeUtc(assetsPath) >= File.GetLastWriteTimeUtc(projectFilePath))
            return ResolveReferencesFromAssets(assetsPath, globalPackagesFolder, targetFramework);

        if (frameworkReferences.IsDefaultOrEmpty &&
            ResolveDirectlyFromGlobalCache(globalPackagesFolder, targetFramework, packageReferences) is { } direct)
            return direct;

        return allowRestore
            ? RestoreAndResolveReferencesFromAssets(projectFilePath, globalPackagesFolder, targetFramework, packageReferences, frameworkReferences, enableWindowsTargeting)
            : PackageResolutionResult.Empty;
    }

    private static PackageResolutionResult? ResolveDirectlyFromGlobalCache(
        string globalPackagesFolder,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences)
    {
        var resolved = ImmutableArray.CreateBuilder<string>();
        var resolvedMacros = ImmutableArray.CreateBuilder<string>();
        var resolvedMacroDependencies = ImmutableArray.CreateBuilder<string>();
        var resolvedAnalyzers = ImmutableArray.CreateBuilder<string>();

        foreach (var package in packageReferences)
        {
            // Only an included lower bound can identify the cached package directly.
            var range = package.Version.Trim();
            if (range.StartsWith('(') || (range.StartsWith('[') && range[1..].TrimStart().StartsWith(',')))
                return null;

            var version = NuGetFrameworkPackResolver.NormalizeVersionRange(range);
            if (string.IsNullOrWhiteSpace(version))
                return null;

            var packageRoot = Path.Combine(globalPackagesFolder, package.Id.ToLowerInvariant(), version.ToLowerInvariant());
            if (!Directory.Exists(packageRoot) || HasPackageDependencies(packageRoot))
                return null;

            var references = ResolveAssembliesFromGroupFolder(packageRoot, "ref", targetFramework);
            var implementations = ResolveAssembliesFromGroupFolder(packageRoot, "lib", targetFramework);
            var analyzers = ResolveAnalyzerAssemblies(packageRoot);
            if (references.IsDefaultOrEmpty && implementations.IsDefaultOrEmpty && analyzers.IsDefaultOrEmpty)
                return null;

            resolved.AddRange(references.IsDefaultOrEmpty ? implementations : references);
            resolvedMacros.AddRange(implementations.Where(MacroAssemblyMetadata.HasCompilerPluginMarker));
            resolvedMacroDependencies.AddRange(implementations);
            resolvedAnalyzers.AddRange(analyzers);
        }

        if (resolvedMacros.Count > 0 && !CanResolveMacroDependenciesDirectly(resolvedMacros, resolvedMacroDependencies))
            return null;

        return CreatePackageResolution(resolved, resolvedMacros, resolvedMacroDependencies, resolvedAnalyzers);
    }

    private static bool HasPackageDependencies(string packageRoot)
    {
        var nuspecPath = Directory.EnumerateFiles(packageRoot, "*.nuspec", SearchOption.TopDirectoryOnly).FirstOrDefault();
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
        var availableAssemblyPaths = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
        foreach (var path in dependencyAssemblyPaths)
        {
            var name = MacroAssemblyMetadata.GetAssemblyName(path);
            if (!string.IsNullOrWhiteSpace(name))
                availableAssemblyPaths.TryAdd(name, path);
        }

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

    private static PackageResolutionResult RestoreAndResolveReferencesFromAssets(
        string projectFilePath,
        string globalPackagesFolder,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences,
        bool enableWindowsTargeting)
    {
        var projectDirectory = Path.GetDirectoryName(projectFilePath)
            ?? throw new InvalidOperationException($"Unable to determine project directory for '{projectFilePath}'.");
        var scratchDir = Path.Combine(projectDirectory, ".raven", "nuget-restore", Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(scratchDir);

        var tempProjectPath = Path.Combine(scratchDir, "Restore.csproj");
        try
        {
            WriteTemporaryRestoreProject(tempProjectPath, targetFramework, packageReferences, frameworkReferences, enableWindowsTargeting);
            Restore(tempProjectPath, projectDirectory, globalPackagesFolder);

            var assetsPath = Path.Combine(scratchDir, "obj", "project.assets.json");
            if (!File.Exists(assetsPath))
                throw new InvalidOperationException($"Restore succeeded but '{assetsPath}' was not generated.");

            return ResolveReferencesFromAssets(assetsPath, globalPackagesFolder, targetFramework);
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

    internal static void WriteTemporaryRestoreProject(
        string path,
        string targetFramework,
        ImmutableArray<PackageReferenceInfo> packageReferences,
        ImmutableArray<FrameworkReferenceInfo> frameworkReferences,
        bool enableWindowsTargeting)
    {
        using var writer = XmlWriter.Create(path);
        writer.WriteStartElement("Project");
        writer.WriteAttributeString("Sdk", "Microsoft.NET.Sdk");
        writer.WriteStartElement("PropertyGroup");
        writer.WriteElementString("TargetFramework", targetFramework);
        if (enableWindowsTargeting)
            writer.WriteElementString("EnableWindowsTargeting", "true");
        writer.WriteEndElement();
        writer.WriteStartElement("ItemGroup");
        foreach (var package in packageReferences)
        {
            writer.WriteStartElement("PackageReference");
            writer.WriteAttributeString("Include", package.Id);
            writer.WriteAttributeString("Version", package.Version);
            writer.WriteEndElement();
        }

        foreach (var framework in frameworkReferences)
        {
            writer.WriteStartElement("FrameworkReference");
            writer.WriteAttributeString("Include", framework.Name);
            writer.WriteEndElement();
        }

        writer.WriteEndElement();
        writer.WriteEndElement();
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
        var outputTask = process.StandardOutput.ReadToEndAsync();
        var errorTask = process.StandardError.ReadToEndAsync();
        process.WaitForExit();
        var stdout = outputTask.GetAwaiter().GetResult();
        var stderr = errorTask.GetAwaiter().GetResult();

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
        var targetDirectory = Path.Combine(packageRoot, groupFolder, targetFramework);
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
