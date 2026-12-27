using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Scripting;

internal static class RuntimeMetadataReferenceResolver
{
    internal static ImmutableArray<MetadataReference> CreateReferences(
        IEnumerable<MetadataReference>? additionalReferences = null)
    {
        var paths = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        var references = ImmutableArray.CreateBuilder<MetadataReference>();

        void AddPath(string? path)
        {
            if (string.IsNullOrWhiteSpace(path) || !File.Exists(path))
                return;

            var fullPath = Path.GetFullPath(path);
            if (paths.Add(fullPath))
                references.Add(MetadataReference.CreateFromFile(fullPath));
        }

        if (AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES") is string platformAssemblies)
        {
            foreach (var path in platformAssemblies.Split(
                         Path.PathSeparator,
                         StringSplitOptions.RemoveEmptyEntries))
            {
                AddPath(path);
            }
        }

        foreach (var assembly in AppDomain.CurrentDomain.GetAssemblies())
        {
            if (!assembly.IsDynamic)
                AddPath(assembly.Location);
        }

        if (additionalReferences is not null)
        {
            foreach (var reference in additionalReferences.OfType<PortableExecutableReference>())
                AddPath(reference.FilePath);
        }

        return references.DrainToImmutable();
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
