using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Scripting;

internal static class RuntimeMetadataReferenceResolver
{
    internal static ImmutableArray<MetadataReference> CreateReferences(
        IEnumerable<MetadataReference>? additionalReferences = null)
    {
        var platform = AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES") as string;
        var paths = platform?.Split(Path.PathSeparator, StringSplitOptions.RemoveEmptyEntries) ?? [];
        return CreateReferencesFromPaths(paths, additionalReferences, AppDomain.CurrentDomain.GetAssemblies());
    }

    internal static ImmutableArray<MetadataReference> CreateReferencesFromPaths(
        IEnumerable<string> paths, IEnumerable<MetadataReference>? additionalReferences,
        System.Reflection.Assembly[]? loaded = null)
    {
        var indices = new Dictionary<string, int>(StringComparer.OrdinalIgnoreCase);
        var references = ImmutableArray.CreateBuilder<MetadataReference>();
        foreach (var path in paths)
            AddPath(indices, references, path, true);

        if (loaded is not null)
        {
            foreach (var assembly in loaded)
            {
                if (!assembly.IsDynamic)
                    AddPath(indices, references, assembly.Location, true);
            }
        }

        if (additionalReferences is not null)
        {
            foreach (var reference in additionalReferences.OfType<PortableExecutableReference>())
                AddPath(indices, references, reference.FilePath, false);
        }

        return references.DrainToImmutable();
    }

    private static void AddPath(Dictionary<string, int> indices, ImmutableArray<MetadataReference>.Builder references,
        string? path, bool discovered)
    {
        if (string.IsNullOrWhiteSpace(path) || !File.Exists(path))
            return;

        var fullPath = Path.GetFullPath(path);
        if (indices.TryGetValue(fullPath, out var index))
        {
            // An explicit request takes precedence without changing reference order.
            if (!discovered && references[index] is PortableExecutableReference { IsRuntimeDiscovery: true })
                references[index] = MetadataReference.CreateFromFile(fullPath);
            return;
        }

        indices.Add(fullPath, references.Count);
        references.Add(new PortableExecutableReference(fullPath, discovered));
    }

    // Only the discovered prefix is optional. Preserve explicit references in caller order.
    internal static MetadataReference[] ForSubmission(ImmutableArray<MetadataReference> references, int discoveredCount)
    {
        var result = references.ToArray();
        var count = 0;
        for (var i = 0; i < result.Length; i++)
        {
            var reference = result[i];
            if (i < discoveredCount && reference is PortableExecutableReference file && !File.Exists(file.FilePath))
                continue;

            if (count != i)
                result[count] = reference;
            count++;
        }

        if (count != result.Length)
            Array.Resize(ref result, count);
        return result;
    }
}
