using System.Collections.Immutable;
using System.Security.Cryptography;
using System.Text.Json;

namespace Raven.CodeAnalysis.NeoClr;

/// <summary>Reads the native source-core SDK catalog. Its framework modules ship as one versioned set.</summary>
internal static class NeoClrProjectSdkResolver
{
    internal static ProjectSdkInputs Resolve(string? bundleRoot, string? releaseManifest,
        string projectPath, IReadOnlyList<PackageReferenceInfo> dependencies)
    {
        if (string.IsNullOrWhiteSpace(bundleRoot))
            throw new InvalidDataException($"Select a neoCLR SDK using NeoClrBundleRoot to open '{projectPath}'.");
        var lib = Path.GetFullPath(Path.Combine(bundleRoot, "lib"));
        var catalogPath = Path.Combine(lib, "bundle.json");
        var catalogBytes = File.ReadAllBytes(catalogPath);
        try
        {
            using var catalog = JsonDocument.Parse(catalogBytes);
            var sdk = catalog.RootElement;
            if (sdk.GetProperty("kind").GetString() != "native-source-core-class-library" || sdk.GetProperty("version").GetInt32() != 1)
                throw new InvalidDataException($"Unsupported neoCLR SDK catalog '{catalogPath}'.");
            var inputs = ImmutableArray.CreateBuilder<string>();
            inputs.Add(catalogPath);
            var modules = sdk.GetProperty("assemblyNames").EnumerateArray().Select(item => item.GetString()!).ToArray();
            if (dependencies.Count > 0)
            {
                string? version;
                if (sdk.TryGetProperty("packageVersion", out var declared))
                    version = declared.GetString();
                else
                {
                    if (string.IsNullOrWhiteSpace(releaseManifest))
                        throw new InvalidDataException($"SDK '{catalogPath}' requires NeoClrReleaseManifest to verify its package version for '{dependencies[0].Id}'.");
                    var manifestPath = Path.GetFullPath(releaseManifest);
                    inputs.Add(manifestPath);
                    using var release = JsonDocument.Parse(File.ReadAllBytes(manifestPath));
                    var digest = Convert.ToHexString(SHA256.HashData(catalogBytes));
                    if (!digest.Equals(release.RootElement.GetProperty("frameworkCatalogSha256").GetString(), StringComparison.OrdinalIgnoreCase))
                        throw new InvalidDataException($"Release manifest '{manifestPath}' does not identify SDK catalog '{catalogPath}'.");
                    version = release.RootElement.GetProperty("version").GetString();
                }
                foreach (var package in dependencies)
                    if (package.Version != version || !modules.Contains(package.Id, StringComparer.Ordinal))
                        throw new InvalidDataException($"Package '{package.Id}' version '{package.Version}' is unavailable in neoCLR SDK '{catalogPath}' ({version}).");
            }

            string Artifact(string file)
            {
                if (string.IsNullOrEmpty(file) || Path.GetFileName(file) != file || file.Contains('\\'))
                    throw new InvalidDataException($"Invalid artifact name '{file}' in '{catalogPath}'.");
                var path = Path.Combine(lib, file);
                using var stream = File.OpenRead(path);
                if (!Convert.ToHexString(SHA256.HashData(stream)).Equals(sdk.GetProperty("files").GetProperty(file).GetString(), StringComparison.OrdinalIgnoreCase))
                    throw new InvalidDataException($"SDK artifact '{path}' differs from its catalog.");
                return path;
            }
            var references = modules.Select(name => Artifact(name + ".dll")).ToImmutableArray();
            var core = sdk.GetProperty("objectAssembly").GetString()!;
            var properties = ImmutableDictionary<string, string>.Empty
                .Add("RavenNeoClrNativeCoreReference", Artifact(core + ".dll"))
                .Add("RavenNeoClrRuntimeSeed", Artifact(sdk.GetProperty("runtimeSeed").GetString()!))
                .Add("RavenNeoClrRuntimeContracts", Artifact("ownership.json"))
                .Add("RavenNeoClrAsyncLibrary", core)
                .Add("RavenNeoClrRuntimeAsyncHelper", "RuntimeAwaitProvider.Bridge");
            return new(properties, references, [Artifact("RuntimeAwait.rvn"), Artifact("RuntimeGenerator.rvn")], inputs.ToImmutable());
        }
        catch (Exception ex) when (ex is JsonException or KeyNotFoundException or InvalidOperationException or FormatException)
        {
            throw new InvalidDataException($"Invalid neoCLR SDK or release manifest for '{catalogPath}': {ex.Message}", ex);
        }
    }
}
