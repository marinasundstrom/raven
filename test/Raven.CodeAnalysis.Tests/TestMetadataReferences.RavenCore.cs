using System;
using System.IO;

namespace Raven.CodeAnalysis.Tests;

internal static partial class TestMetadataReferences
{
    private static readonly Lazy<MetadataReference> s_ravenCore = new(() =>
    {
        var path = Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll");
        if (!File.Exists(path))
        {
            throw new FileNotFoundException(
                "Raven.Core.dll was not found in the test output directory. Build the Raven.Core project reference before running these tests.",
                path);
        }

        return MetadataReference.CreateFromFile(path);
    });

    private static readonly Lazy<MetadataReference[]> s_defaultWithRavenCore = new(() =>
        [.. Default, RavenCore]);

    public static MetadataReference RavenCore => s_ravenCore.Value;

    public static MetadataReference[] DefaultWithRavenCore => s_defaultWithRavenCore.Value;
}
