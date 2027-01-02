#if NEOCLR_METADATA
using System.Security.Cryptography;
using System.Text.Json;
using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;

namespace Raven;

// Only the build driver consumes this witness. MSBuild/TOML still evaluate the
// current project, including conditions, imports, glob membership and ordering.
internal static class NeoClrProjectPreflight
{
    internal static NeoClrBuildReceipt? TryPrepare(RavenProjectSystemService service, string path, string output)
    {
        try { return Prepare(service, path, output); }
        catch (Exception error) when (error is IOException or UnauthorizedAccessException or InvalidDataException)
        {
            // Let the authoritative workspace report diagnostics in its usual order.
            return null;
        }
    }

    // Compare the files with the snapshots actually consumed by the successful
    // compilation before certifying them for another process.
    internal static bool MatchesBoundInputs(Project project, NeoClrProjectConfiguration config)
    {
        try
        {
            return project.Documents.All(d => d.FilePath is { } path && File.Exists(path) &&
                    File.ReadAllText(path) == d.Text.ToString()) &&
                config.Catalog.Dependencies.All(d => d.Reference is NeoClrMetadataReference { FilePath: { } path } &&
                    d.NativeArtifactSha256 is { } hash && string.Equals(hash, NeoClrBuildReceipt.FileHash(path),
                        StringComparison.OrdinalIgnoreCase));
        }
        catch (Exception error) when (error is IOException or UnauthorizedAccessException)
        {
            return false;
        }
    }

    private static NeoClrBuildReceipt? Prepare(RavenProjectSystemService service, string path, string output)
    {
        var project = service.GetEvaluatedProject(path);
        var properties = project.TargetProperties;
        var core = properties.GetValueOrDefault("RavenNeoClrNativeCoreReference");
        if (project.CompilationOptions.TargetPlatform != TargetPlatform.NeoCLR || core is null || !Path.IsPathFullyQualified(core) || project.IsCompilerPlugin ||
            project.ProjectReferencePaths.Length != 0 || project.AnalyzerReferencePaths.Length != 0 ||
            project.PackageReferences.Length != 0 || project.EmbeddedResources.Length != 0 ||
            project.CompilerGeneratedFilesOutputPath is not null ||
            project.DocumentationOptions.XmlDocumentationFile is not null ||
            project.DocumentationOptions.MarkdownDocumentationOutputPath is not null)
            return null;

        var generators = project.GeneratorReferencePaths;
        // The SDK builder records the exact digest of a generator audited to
        // depend solely on this compilation. Arbitrary plugins must run live.
        if (generators.Length != 0)
        {
            if (generators.Length != 1 || Environment.GetEnvironmentVariable("NeoClrBundleRoot") is not { } bundle)
                return null;
            var generator = generators[0];
            var packaged = Path.Combine(Path.GetFullPath(bundle), "sdk", "frameworks", Path.GetFileName(generator));
            var stamp = packaged + ".compilation-only.sha256";
            if (!string.Equals(packaged, generator, OperatingSystem.IsWindows() ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal) ||
                !File.Exists(stamp) || !string.Equals(File.ReadAllText(stamp).Trim(), NeoClrBuildReceipt.FileHash(generator), StringComparison.OrdinalIgnoreCase))
                return null;
        }

        var inputs = service.GetMetadataInputPaths(path).Concat(project.EvaluationInputPaths)
            .Concat(project.SdkInputPaths).Concat(generators).Append(Path.Combine(Path.GetDirectoryName(core)!, "bundle.json"));
        // Include sibling DLLs, since a private reference can bring in other
        // private dependencies from its directory. A changed set is a miss.
        var directories = project.MetadataReferencePaths.Concat(generators).Append(core)
            .Select(p => Path.GetDirectoryName(p)!).Append(AppContext.BaseDirectory).Distinct(StringComparer.Ordinal);
        inputs = inputs.Concat(directories.SelectMany(dir => Directory.EnumerateFiles(dir, "*")
            .Where(p => Path.GetExtension(p).Equals(".dll", StringComparison.OrdinalIgnoreCase))));
        inputs = inputs.Concat(Directory.EnumerateFiles(AppContext.BaseDirectory, "*.json"));
        var options = project.CompilationOptions;
        var parse = project.ParseOptions;
        var witness = new
        {
            path, output, project.Name, project.AssemblyName, project.TargetFramework, project.Configuration,
            project.PackageVersion, project.PreludeOptions, project.GeneratedSourceDirectory, project.EmbeddedResources,
            project.DocumentationOptions, project.MetadataReferencePaths, generators, project.SdkSourcePaths,
            project.PackageReferences, project.FrameworkReferences,
            Properties = properties.OrderBy(p => p.Key, StringComparer.Ordinal),
            Settings = NeoClrBuildReceipt.EffectiveOptions(options, parse),
            Documents = project.Documents.Select(d => new { d.Name, d.FilePath, Text = Convert.ToHexString(d.Text.GetChecksum().AsSpan()) }),
            Files = inputs.Distinct(StringComparer.Ordinal).Order(StringComparer.Ordinal)
                .Select(p => new { Path = p, Hash = NeoClrBuildReceipt.ContentHash(p) })
        };
        var digest = Convert.ToHexString(SHA256.HashData(JsonSerializer.SerializeToUtf8Bytes(witness)));
        var receipt = NeoClrBuildReceipt.ReceiptPath(path, output);
        var directory = Path.GetDirectoryName(output)!;
        var outputs = new List<string> { receipt, output };
        if (Directory.Exists(directory))
        {
            // A private dependency can be added, removed or replaced independently
            // of the worker. Include membership as well as contents.
            outputs.AddRange(Directory.EnumerateFiles(directory, "*.dll").Order(StringComparer.Ordinal));
        }
        var normalOutput = Path.Combine(Path.GetDirectoryName(path)!, "bin", "neoclr", project.AssemblyName + ".dll");
        if (options.OutputKind != OutputKind.DynamicallyLinkedLibrary || output != normalOutput)
            outputs.Add(Path.ChangeExtension(output, ".deps.json"));
        if (project.DocumentationOptions.GenerateXmlDocumentation) outputs.Add(Path.ChangeExtension(output, ".xml"));
        if (project.DocumentationOptions.GenerateMarkdownDocumentation) outputs.Add(Path.ChangeExtension(output, ".docs"));
        return new(receipt + ".preflight", digest, outputs.Distinct(StringComparer.Ordinal).ToArray());
    }
}
#endif
